package review

import bbplugin.BbApi
import reviewcore.{BuildEvent, Diagnostic, IndexedFile}
import upickle.default.read

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js
import scala.util.{Failure, Success}

/** How far a build is, by module. */
final case class Progress(modules: Vector[(String, Option[Int])], problems: Int)

/** Compiles commits one at a time, in the worktree that has them checked out.
  *
  * @param changed called with a commit whose build moved on
  */
final class Builds(bb: BbApi, store: Store, program: String, changed: (Repo, String) => Unit)(using ExecutionContext):
  private final case class Job(place: Place, sha: String)

  private var waiting                                    = Vector.empty[Job]
  private var running: Option[(Job, Option[Child])]    = None
  private var progress                                   = Progress(Vector.empty, 0)

  def progressOf(repo: Repo, sha: String): Option[Progress] =
    running.collect { case (job, _) if job.place.repo == repo && job.sha == sha => progress }

  /** Compiles the commit when its turn comes, unless it is already waiting. A commit still waiting in the same worktree is dropped, since the
    * worktree has moved on from it.
    */
  def request(place: Place, sha: String): Unit =
    val job = Job(place, sha)
    if !running.exists(_._1 == job) && !waiting.contains(job) then
      val (outdated, others) = waiting.partition(_.place.folder == place.folder)
      outdated.foreach(j => record(j, Build(BuildState.Unknown, MovedOn, Vector.empty)))
      waiting = others :+ job
      record(job, Build(BuildState.Queued, "", Vector.empty))
      next()

  def stop(): Unit =
    waiting = Vector.empty
    // Not SIGKILL: the program has a build server of its own to stop.
    running.foreach((_, process) => process.foreach(_.kill("SIGTERM")))

  private val MovedOn = "the worktree had already moved on to other changes"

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
    val git = Git(job.place.folder)
    git.isAt(job.sha).flatMap {
      case false => Future.successful(Build(BuildState.Unknown, MovedOn, Vector.empty))
      case true =>
        record(job, Build(BuildState.Running, "", Vector.empty))
        val index = s"${Os.tmpdir()}/bb-review-${job.sha}.ndjson"
        val found = Vector.newBuilder[Diagnostic]
        val ended = Promise[Either[String, Boolean]]()
        val process = Programs.lines(
          program,
          Seq(job.place.folder, index),
          job.place.folder,
          // mise refuses the settings of a folder it hasn't seen, and each worktree is one.
          Map("MISE_TRUSTED_CONFIG_PATHS" -> job.place.folder),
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
          case Left(reason) => Future.successful(Build(BuildState.Unknown, reason, Vector.empty))
          case Right(ok) =>
            // A file changed while the compiler ran can change what names mean in files that weren't.
            git.isAt(job.sha).flatMap {
              case false => Future.successful(Build(BuildState.Unknown, "the worktree changed while it was compiling", Vector.empty))
              case true =>
                git.filesOf(job.sha).map { tracked =>
                  if ok then
                    val files = Fs.readFileSync(index, "utf8").linesIterator.map(read[IndexedFile](_)).filter(f => tracked(f.path)).toVector
                    store.saveNames(job.place.repo, job.sha, files)
                  Build(if ok then BuildState.Passed else BuildState.Failed, "", found.result().distinct)
                }
            }
        }.andThen(_ => Fs.rmSync(index, js.Dynamic.literal("force" -> true)))
    }
