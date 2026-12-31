package review

import reviewcore.*

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js
import scala.util.{Failure, Success}

/** Puts prompts to models through the command line programs of their makers, each in a session of its own.
  *
  * @param atOnce how many may run at the same time
  */
final class Models(atOnce: Int)(using ExecutionContext):
  private val Seconds   = 150
  private val GitReads  = List("show", "log", "grep", "ls-tree", "diff", "cat-file").map(c => s"git $c")
  private var free      = atOnce
  private val waiting   = mutable.Queue.empty[Promise[Unit]]

  /** Asks a model, named with its effort, to answer in the form of the schema. It can read the git repository in the folder. */
  def ask(choice: String, prompt: String, schema: ujson.Value, folder: String): Future[ujson.Value] =
    val turn = Promise[Unit]()
    if free > 0 then { free -= 1; turn.success(()) } else waiting.enqueue(turn)
    turn.future.flatMap(_ => run(choice, prompt, ujson.write(schema), folder)).andThen { _ =>
      if waiting.isEmpty then free += 1 else waiting.dequeue().success(())
    }

  private def run(choice: String, prompt: String, schema: String, folder: String): Future[ujson.Value] =
    val Array(model, effort) = choice.split(" ") match
      case words @ Array(_, _) => words
      case _                   => throw Exception(s"\"$choice\" has to be a model and an effort")
    val files = Fs.mkdtempSync(s"${Os.tmpdir()}/bb-review-")
    def start(program: String, args: Seq[String], stdin: String) =
      // With these variables a program would take itself for a part of the thread or session that bb was started from.
      Programs.run(program, args, stdin, folder = Some(folder), without = name => name.startsWith("BB_") || name.startsWith("CLAUDE"), seconds = Some(Seconds)).map { ran =>
        if ran.code == 0 then ran.text
        else if ran.code == -1 then throw Exception(s"it took more than $Seconds seconds")
        else throw Exception(Option(ran.err.trim).filter(_.nonEmpty).getOrElse(ran.text.trim).takeRight(300))
      }
    val answer =
      if model.startsWith("gemini") then
        Fs.writeFileSync(s"$files/settings.json", ujson.write(ujson.Obj("permissions" -> ujson.Obj("allow" -> GitReads.map(c => s"command($c)")))))
        start(
          "agy",
          Seq("-p", prompt, "--model", s"$model-$effort", "--sandbox", "--settings", s"$files/settings.json", "--output-format", "json", "--json-schema", schema),
          ""
        ).map(ujson.read(_)("structured_output"))
      else if model.startsWith("gpt") then
        Fs.writeFileSync(s"$files/schema.json", schema)
        start(
          "codex",
          Seq("exec", "--ignore-user-config", "--ephemeral", "-s", "read-only", "-m", model, "-c", s"model_reasoning_effort=$effort") ++
            Seq("--output-schema", s"$files/schema.json", "-o", s"$files/answer.json", "-"),
          prompt
        ).map(_ => ujson.read(Fs.readFileSync(s"$files/answer.json", "utf8")))
      else
        start(
          "claude",
          Seq("-p", "--safe-mode", "--strict-mcp-config", "--permission-mode", "dontAsk", "--no-session-persistence", "--model", model, "--effort", effort) ++
            Seq("--tools", "Bash", "--allowedTools") ++ GitReads.map(c => s"Bash($c:*)") ++ Seq("--output-format", "json", "--json-schema", schema),
          prompt
        ).map { out =>
          ujson.read(out) match
            // What it prints when the user's settings turn verbose on
            case ujson.Arr(events) => events.find(_("type").str == "result").getOrElse(throw Exception("it gave no result"))("structured_output")
            case result            => result("structured_output")
        }
    answer.andThen(_ => Fs.rmSync(files, js.Dynamic.literal("force" -> true, "recursive" -> true)))

/** What an agent says against a problem that a check found. */
final case class Disagreement(problem: String, why: String) derives upickle.default.Reader

/** Has commits judged by models that didn't write them.
  *
  * @param questions the questions to ask, as they are now
  */
final class Checks(store: Store, models: Models, questions: () => Vector[Question], log: String => Unit)(using ExecutionContext):
  /** Why a question has no answer, by what it was asked about. */
  private val unanswered = mutable.Map.empty[String, String]

  /** The questions that apply to a commit, each with its answer if there is one, or else with why there is none if it was asked. */
  def of(repo: Repo, commit: Candidate): Vector[(Question, Either[Option[String], Answer])] =
    commit.applicable(questions()).map { q =>
      val key = commit.key(q)
      q -> store.answer(repo, key).toRight(unanswered.get(key))
    }

  /** Asks the questions that have no answer yet. Returns the problems still open in the answers to all but those left out by `onlyChanged`.
    *
    * @param before      what the commit was before this change of it. What the author disagreed with then still counts where it can still apply.
    * @param onlyChanged whether to leave out the questions for which nothing is different from `before`
    * @param disagree    what the author says against problems found before
    * @param makeCommit  makes the commit in git for the models to read, if there is anything to ask
    */
  def ask(repo: Repo, folder: String, commit: Candidate, before: Option[Candidate], onlyChanged: Boolean, disagree: Vector[Disagreement])(makeCommit: => Future[String]): Future[Vector[Problem]] =
    val all      = commit.applicable(questions())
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
    def disputedIn(q: Question)       = disputed.filter(_.id.startsWith(s"${q.id}-"))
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
            firstAnswer(together, prompt, folder, together.head.models.toList, Nil).map {
              case Right(answers) => answers.foreach { (q, a) => unanswered -= commit.key(q); save(q, a) }
              case Left(why)      => together.foreach(q => unanswered(commit.key(q)) = why)
            }
          }).map(_ => ())
        }
    asked.map(_ => concerned.flatMap(q => store.answer(repo, commit.key(q))).flatMap(_.openProblems))

  private def firstAnswer(asked: Vector[Question], prompt: String, folder: String, from: List[String], problems: List[String]): Future[Either[String, Map[Question, Answer]]] =
    from match
      case Nil => Future.successful(Left(problems.reverse.mkString("; ")))
      case choice :: others =>
        Future.unit.flatMap(_ => models.ask(choice, prompt, Candidate.schema(asked), folder)).map(Candidate.answers(asked, _, choice)).transformWith {
          case Success(answers) => Future.successful(Right(answers))
          case Failure(e) =>
            log(s"$choice gave no answer to ${asked.map(_.id).mkString(", ")}: ${e.getMessage}")
            firstAnswer(asked, prompt, folder, others, s"$choice: ${e.getMessage}" :: problems)
        }

object Checks:
  def listing(problems: Vector[Problem]): String =
    problems.map(p => s"- ${p.id}, at ${p.where}: ${p.problem}\n  Evidence: ${p.evidence}").mkString("\n")
