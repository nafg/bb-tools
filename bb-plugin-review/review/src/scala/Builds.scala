package review

import bbplugin.BbApi
import reviewcore.{BuildEvent, Diagnostic, IndexedFile}
import upickle.default.read

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js
import scala.util.{Failure, Success}

/** How far a build is, by module. */
final case class Progress(modules: Vector[(String, Option[Int])], problems: Int)

/** Compiles commits one at a time, in the worktree that has them checked out, or in a side checkout when it no longer does.
  *
  * @param changed called with a commit whose build moved on
  */
final class Builds(bb: BbApi, store: Store, checkouts: SideCheckouts, program: String, changed: (Repo, String) => Unit)(using ExecutionContext):
  private final case class Job(place: Place, sha: String)

  private var waiting                                    = Vector.empty[Job]
  private var running: Option[(Job, Option[Child])]    = None
  private var progress                                   = Progress(Vector.empty, 0)

  def progressOf(repo: Repo, sha: String): Option[Progress] =
    running.collect { case (job, _) if job.place.repo == repo && job.sha == sha => progress }

  /** Compiles the commit when its turn comes, unless it is already waiting. */
  def request(place: Place, sha: String): Unit =
    val job = Job(place, sha)
    if !running.exists(_._1 == job) && !waiting.contains(job) then
      waiting = waiting :+ job
      record(job, Build(BuildState.Queued, "", Vector.empty))
      next()

  def stop(): Unit =
    waiting = Vector.empty
    // Not SIGKILL: the program has a build server of its own to stop.
    running.foreach((_, process) => process.foreach(_.kill("SIGTERM")))

  private def record(job: Job, build: Build): Unit =
    store.save(job.place.repo, job.sha, build)
    changed(job.place.repo, job.sha)

  private def next(): Unit =
    if running.isEmpty then
      waiting.headOption.foreach { job =>
        waiting = waiting.tail
        running = Some(job -> None)
        progress = Progress(Vector.empty, 0)
        compile(job).onComplete { result =>
          running = None
          record(
            job,
            result match
              case Success(build) => build
              case Failure(e)     => Build(BuildState.Unknown, e.getMessage, Vector.empty)
          )
          next()
        }
      }

  private def compile(job: Job): Future[Build] =
    def aside = checkouts.at(job.place, job.sha).flatMap(compile(job, _)).map(_.getOrElse(Build(BuildState.Unknown, "its checkout was changed while it was compiling", Vector.empty)))
    val worktree = job.place.folder
    (if Fs.existsSync(worktree) then Git(worktree).isAt(job.sha) else Future.successful(false)).flatMap {
      case true  => compile(job, worktree).flatMap(_.fold(aside)(Future.successful))
      case false => aside
    }

  /** Compiles the commit in a folder that has it checked out. None if the folder changed meanwhile, which makes the result worthless. */
  private def compile(job: Job, folder: String): Future[Option[Build]] =
    val git = Git(folder)
    progress = Progress(Vector.empty, 0)
    record(job, Build(BuildState.Running, "", Vector.empty))
    val index = s"${Os.tmpdir()}/bb-review-${job.sha}.ndjson"
    val found = Vector.newBuilder[Diagnostic]
    val ended = Promise[Either[String, Boolean]]()
    val process = Programs.lines(
      program,
      Seq(folder, index),
      folder,
      // mise refuses the settings of a folder it hasn't seen, and each worktree is one.
      Map("MISE_TRUSTED_CONFIG_PATHS" -> folder),
      line =>
        scala.util.Try(read[BuildEvent](line)).getOrElse(BuildEvent.Log(line)) match
          case BuildEvent.Progress(module, percent) =>
            progress = progress.copy(modules = progress.modules.filterNot(_._1 == module) :+ (module -> percent))
            changed(job.place.repo, job.sha)
          case BuildEvent.Found(diagnostic) =>
            found += diagnostic
            progress = progress.copy(problems = progress.problems + 1)
            changed(job.place.repo, job.sha)
          case BuildEvent.Log(line)      => bb.log.debug(line)
          case BuildEvent.Done(ok, _)    => { val _ = ended.trySuccess(Right(ok)) }
          case BuildEvent.Failed(reason) => { val _ = ended.trySuccess(Left(reason)) }
    ) { (code, err) =>
      val _ = ended.trySuccess(Left(s"the build program ended with exit code $code: ${err.trim.linesIterator.toList.lastOption.getOrElse("")}"))
    }
    running = Some(job -> Some(process))
    ended.future.flatMap {
      case Left(reason) => Future.successful(Some(Build(BuildState.Unknown, reason, Vector.empty)))
      case Right(ok) =>
        // A file changed while the compiler ran can change what names mean in files that weren't.
        git.isAt(job.sha).flatMap {
          case false => Future.successful(None)
          case true =>
            git.filesOf(job.sha).map { files =>
              val diagnostics = found.result().distinct
              if !ok then Some(Build(BuildState.Failed, "", diagnostics))
              else
                val named = Fs.readFileSync(index, "utf8").linesIterator.map(read[IndexedFile](_)).filter(f => files.contains(f.path)).toVector
                store.saveNames(job.place.repo, job.sha, named)
                Some(Build(BuildState.Passed, "", store.allWarnings(job.place.repo, files, diagnostics)))
            }
        }
    }.andThen(_ => Fs.rmSync(index, js.Dynamic.literal("force" -> true)))
