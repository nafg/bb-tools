package review

import reviewcore.IndexedFile
import upickle.default.read

import scala.concurrent.{ExecutionContext, Future}
import scala.util.{Failure, Success}

/** Compiles commits one at a time, in the worktree that has them checked out, or in a side checkout when it no longer does.
  *
  * @param changed called with a commit whose build moved on
  */
final class Builds(store: Store, checkouts: SideCheckouts, machines: Machines, changed: (Repo, String) => Unit)(using ExecutionContext):
  private final case class Job(place: Place, sha: String)

  private var waiting                                    = Vector.empty[Job]
  private var running: Option[Job]                        = None
  private var progress                                   = Progress(Vector.empty, 0)

  def progressOf(repo: Repo, sha: String): Option[Progress] =
    running.filter(job => job.place.repo == repo && job.sha == sha).map(_ => progress)

  /** Compiles the commit when its turn comes, unless it is already waiting. */
  def request(place: Place, sha: String): Unit =
    val job = Job(place, sha)
    if !running.contains(job) && !waiting.contains(job) then
      waiting = waiting :+ job
      record(job, Build(BuildState.Queued, "", Vector.empty))
      next()

  def cancelWaiting(place: Place, sha: String): Unit =
    val job = Job(place, sha)
    if waiting.contains(job) then
      waiting = waiting.filterNot(_ == job)
      // Another thread's branch can have the same commit.
      if !waiting.exists(other => other.sha == sha && other.place.repo == place.repo) then
        record(job, Build(BuildState.Unknown, "another commit has taken its place", Vector.empty))

  private def record(job: Job, build: Build): Unit =
    store.save(job.place.repo, job.sha, build)
    changed(job.place.repo, job.sha)

  private def next(): Unit =
    if running.isEmpty then
      waiting.headOption.foreach { job =>
        waiting = waiting.tail
        running = Some(job)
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
    machines.git(job.place).isAt(job.sha).flatMap {
      case true  => compile(job, job.place.folder).flatMap(_.fold(aside)(Future.successful))
      case false => aside
    }

  /** Compiles the commit in a folder that has it checked out. None if the folder changed meanwhile, which makes the result worthless. */
  private def compile(job: Job, folder: String): Future[Option[Build]] =
    val git = machines.git(job.place.repo.machine, folder)
    progress = Progress(Vector.empty, 0)
    record(job, Build(BuildState.Running, "", Vector.empty))
    machines.compile(job.place.repo.machine, folder) { now =>
      progress = now
      changed(job.place.repo, job.sha)
    }.flatMap { compiled =>
      compiled.result match
        case Left(reason) => Future.successful(Some(Build(BuildState.Unknown, reason, Vector.empty)))
        case Right(ok) =>
          // A file changed while the compiler ran can change what names mean in files that weren't.
          git.isAt(job.sha).flatMap {
            case false => Future.successful(None)
            case true if !ok => Future.successful(Some(Build(BuildState.Failed, "", compiled.diagnostics)))
            case true =>
              git.filesOf(job.sha).map { files =>
                val index = Packed.content(compiled.index).applyDynamic("toString")("utf8").asInstanceOf[String]
                store.saveNames(job.place.repo, job.sha, index.linesIterator.map(read[IndexedFile](_)).filter(f => files.contains(f.path)).toVector)
                Some(Build(BuildState.Passed, "", store.allWarnings(job.place.repo, files, compiled.diagnostics)))
              }
          }
    }
