package review

import reviewcore.*

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.util.{Failure, Success}

/** Puts prompts to models, each in a session of its own.
  *
  * @param atOnce how many may run at the same time
  */
final class Models(machines: Machines, atOnce: Int)(using ExecutionContext):
  private var free      = atOnce
  private val waiting   = mutable.Queue.empty[Promise[Unit]]

  /** Asks a model to answer in the form of the schema. It can read the place's git repository. */
  def ask(model: Model, prompt: String, schema: ujson.Value, place: Place): Future[ujson.Value] =
    val turn = Promise[Unit]()
    if free > 0 then { free -= 1; turn.success(()) } else waiting.enqueue(turn)
    turn.future.flatMap(_ => machines.call(place.repo.machine, Calls.ask, Calls.Ask(model, prompt, ujson.write(schema), place.folder))).andThen { _ =>
      if waiting.isEmpty then free += 1 else waiting.dequeue().success(())
    }

/** What an agent says against a problem that a check found. */
final case class Disagreement(problem: String, why: String) derives upickle.default.Reader

/** What was answered to a question about the branch in a worktree.
  *
  * @param question     its text
  * @param fingerprints those of the branch's commits then
  */
final case class BranchAnswer(question: String, fingerprints: Vector[String], answer: Answer) derives upickle.default.ReadWriter:
  def isFor(q: Question, branch: Series): Boolean = question == q.text && fingerprints == branch.fingerprints

/** Has commits judged by models that didn't write them.
  *
  * @param questions the questions to ask of a repository's commits that go to a branch
  */
final class Checks(store: Store, models: Models, questions: (Repo, String) => Future[Vector[Question]], log: String => Unit)(using ExecutionContext):
  /** Why a question has no answer, by what it was asked about. */
  private val unanswered = mutable.Map.empty[String, String]

  /** The questions that apply to a commit that goes to `base`, each with its answer if there is one, or else with why there is none if it was asked. */
  def of(repo: Repo, base: String, commit: Candidate): Future[Vector[(Question, Either[Option[String], Answer])]] =
    questions(repo, base).map(answers(repo, commit, _))

  private def answers(repo: Repo, commit: Candidate, questions: Vector[Question]): Vector[(Question, Either[Option[String], Answer])] =
    commit.applicable(questions).map { q =>
      val key = commit.key(q)
      q -> store.answer(repo, key).toRight(unanswered.get(key))
    }

  /** How many problems are open in each of the commits, by its id. */
  def countOpenProblems(place: Place, commits: Series): Future[Map[String, Int]] =
    questions(place.repo, place.base).map { all =>
      commits.commits.map((sha, commit) => sha -> answers(place.repo, commit, all).flatMap(_._2.toOption).map(_.openProblems.length).sum).toMap
    }

  /** Asks the questions that have no answer yet. Returns the problems still open in the answers to all but those left out by `onlyChanged`.
    *
    * @param before      what the commit was before this change of it. What the author disagreed with then still counts where it can still apply.
    * @param onlyChanged whether to leave out the questions for which nothing is different from `before`
    * @param disagree    what the author says against problems found before
    * @param makeCommit  makes the commit in git for the models to read, if there is anything to ask
    */
  def ask(place: Place, commit: Candidate, before: Option[Candidate], onlyChanged: Boolean, disagree: Vector[Disagreement])(makeCommit: => Future[String]): Future[Vector[Problem]] =
    questions(place.repo, place.base).flatMap(all => askThose(commit.applicable(all), place, commit, before, onlyChanged, disagree)(makeCommit))

  private def askThose(all: Vector[Question], place: Place, commit: Candidate, before: Option[Candidate], onlyChanged: Boolean, disagree: Vector[Disagreement])(
      makeCommit: => Future[String]
  ): Future[Vector[Problem]] =
    val repo     = place.repo
    val answered = disagree.map(d => store.problem(repo, d.problem).getOrElse(throw Refused(s"no check found a problem ${d.problem}")).copy(disagree = Some(d.why)))
    val earlier = for
      b       <- before.toVector
      q       <- all
      answer  <- store.answer(repo, b.key(q)).toVector
      problem <- answer.problems.filter(_.disagree.isDefined)
      if q.subject match
        case Subject.Commit  => true
        case Subject.Message => b.message.trim == commit.message.trim
        case _               => commit.files.exists(f => problem.where.contains(f.path))
    yield problem
    val disputed                      = (answered ++ earlier).distinctBy(_.id)
    def disputedIn(q: Question)       = disputed.filter(_.questionName == q.name)
    def save(q: Question, a: Answer) = store.saveAnswer(repo, commit.key(q), a.withDisputed(disputedIn(q)))

    all.foreach(q => if disputedIn(q).nonEmpty then store.answer(repo, commit.key(q)).foreach(save(q, _)))
    val concerned = all.filterNot(q => onlyChanged && before.exists(_.key(q) == commit.key(q)))
    val missing   = concerned.filter(q => store.answer(repo, commit.key(q)).isEmpty)
    val asked =
      if missing.isEmpty then Future.unit
      else
        makeCommit.flatMap { sha =>
          def answerBefore(q: Question) = before.flatMap(b => store.answer(repo, b.key(q)))
          Future.sequence(missing.groupBy(q => (q.subject, q.models, answerBefore(q).isDefined)).values.toVector.map { together =>
            val earlier = before.filter(_ => answerBefore(together.head).isDefined).map(_ -> together.flatMap(answerBefore).flatMap(_.openProblems))
            val prompt  = Candidate.prompt(together, commit, sha, together.flatMap(disputedIn), earlier)
            firstAnswer(together, prompt, place, together.head.models.toList, Nil).map {
              case Right(answers) => answers.foreach { (q, a) => unanswered -= commit.key(q); save(q, a) }
              case Left(why)      => together.foreach(q => unanswered(commit.key(q)) = why)
            }
          }).map(_ => ())
        }
    asked.map(_ => concerned.flatMap(q => store.answer(repo, commit.key(q))).flatMap(_.openProblems))

  /** The questions about the branch as a whole. Each has its answer for the branch as it is now. If it has none, it has the reason why asking
    * it failed, if it was asked. A branch of fewer than two commits has no questions.
    */
  def ofBranch(place: Place, branch: Series): Future[Vector[(Question, Either[Option[String], Answer])]] =
    if branch.commits.length < 2 then Future.successful(Vector.empty)
    else
      questions(place.repo, place.base).map(_.filter(_.subject == Subject.Branch).map { q =>
        val last = store.branchAnswer(place, q.name).filter(_.isFor(q, branch))
        q -> last.map(_.answer).toRight(unanswered.get(unansweredKey(place, q, branch)))
      })

  /** Asks the questions about the branch that have no answer for it as it is. Returns the problems still open.
    *
    * @param disagree what the author says against problems found before
    */
  def askAboutBranch(place: Place, branch: Series, disagree: Vector[Disagreement]): Future[Vector[Problem]] =
    ofBranch(place, branch).flatMap { all =>
      val last = all.flatMap((q, _) => store.branchAnswer(place, q.name).map(q -> _)).toMap
      val known = last.values.flatMap(_.answer.problems).toVector
      val answered = disagree.map(d => known.find(_.id == d.problem).getOrElse(throw Refused(s"no check of this branch found a problem ${d.problem}")).copy(disagree = Some(d.why)))
      // What the author said counts for as long as one of the commits it is about is there.
      val disputed                = (answered ++ known.filter(p => p.disagree.isDefined && branch.has(p))).distinctBy(_.id)
      def disputedIn(q: Question) = disputed.filter(_.questionName == q.name)
      def save(q: Question, a: Answer) = store.saveBranchAnswer(place, q.name, BranchAnswer(q.text, branch.fingerprints, a.withDisputed(disputedIn(q))))
      val (there, missing) = all.partition(_._2.isRight)
      there.foreach { case (q, answer) => answer.foreach(save(q, _)) }
      Future.sequence(missing.map(_._1).groupBy(q => (q.models, last.get(q).filter(_.question == q.text).map(_.fingerprints))).toVector.map { case ((models, before), together) =>
        val prompt = branch.prompt(together, together.flatMap(disputedIn), before.map(_ -> together.flatMap(last.get).flatMap(_.answer.openProblems)))
        firstAnswer(together, prompt, place, models.toList, Nil).map {
          case Right(answers) => answers.foreach { (q, a) => unanswered -= unansweredKey(place, q, branch); save(q, a) }
          case Left(why)      => together.foreach(q => unanswered(unansweredKey(place, q, branch)) = why)
        }
      }).flatMap(_ => ofBranch(place, branch)).map(_.flatMap(_._2.toOption).flatMap(_.openProblems))
    }

  private def unansweredKey(place: Place, question: Question, branch: Series) = (place.repo.id +: place.folder +: question.name +: branch.fingerprints).mkString("\n")

  private def firstAnswer(asked: Vector[Question], prompt: String, place: Place, from: List[Model], problems: List[String]): Future[Either[String, Map[Question, Answer]]] =
    from match
      case Nil => Future.successful(Left(problems.reverse.mkString("; ")))
      case model :: others =>
        Future.unit.flatMap(_ => models.ask(model, prompt, Prompt.schema(asked), place)).map(Prompt.answers(asked, _, model.toString)).transformWith {
          case Success(answers) => Future.successful(Right(answers))
          case Failure(e) =>
            log(s"$model gave no answer to ${asked.map(_.name).mkString(", ")}: ${e.getMessage}")
            firstAnswer(asked, prompt, place, others, s"$model: ${e.getMessage}" :: problems)
        }

object Checks:
  def listing(problems: Vector[Problem]): String =
    problems.map(p => s"- ${p.id}, at ${p.where}: ${p.problem}\n  Evidence: ${p.evidence}").mkString("\n")
