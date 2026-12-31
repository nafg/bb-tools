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

/** Has commits judged by models that didn't write them.
  *
  * @param questions the questions to ask of a repository's commits that go to a branch
  */
final class Checks(store: Store, models: Models, questions: (Repo, String) => Future[Vector[Question]], log: String => Unit)(using ExecutionContext):
  /** Why a question has no answer, by what it was asked about. */
  private val unanswered = mutable.Map.empty[String, String]

  /** The questions that apply to a commit that goes to `base`, each with its answer if there is one, or else with why there is none if it was asked. */
  def of(repo: Repo, base: String, commit: Candidate): Future[Vector[(Question, Either[Option[String], Answer])]] =
    questions(repo, base).map(commit.applicable(_).map { q =>
      val key = commit.key(q)
      q -> store.answer(repo, key).toRight(unanswered.get(key))
    })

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
    def save(q: Question, a: Answer) =
      val against = disputedIn(q)
      val kept    = a.problems.map(p => against.find(_.id == p.id).getOrElse(p))
      val merged  = kept ++ against.filterNot(p => kept.exists(_.id == p.id))
      store.saveAnswer(repo, commit.key(q), if against.isEmpty then a else a.copy(verdict = Verdict.Fail, problems = merged))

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

  private def firstAnswer(asked: Vector[Question], prompt: String, place: Place, from: List[Model], problems: List[String]): Future[Either[String, Map[Question, Answer]]] =
    from match
      case Nil => Future.successful(Left(problems.reverse.mkString("; ")))
      case model :: others =>
        Future.unit.flatMap(_ => models.ask(model, prompt, Candidate.schema(asked), place)).map(Candidate.answers(asked, _, model.toString)).transformWith {
          case Success(answers) => Future.successful(Right(answers))
          case Failure(e) =>
            log(s"$model gave no answer to ${asked.map(_.name).mkString(", ")}: ${e.getMessage}")
            firstAnswer(asked, prompt, place, others, s"$model: ${e.getMessage}" :: problems)
        }

object Checks:
  def listing(problems: Vector[Problem]): String =
    problems.map(p => s"- ${p.id}, at ${p.where}: ${p.problem}\n  Evidence: ${p.evidence}").mkString("\n")
