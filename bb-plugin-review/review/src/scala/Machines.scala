package review

import bbplugin.{BbApi, Dyn}
import reviewcore.ProjectSettings
import upickle.default.{read, write}

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** A machine couldn't do what it was asked, or couldn't be asked. */
final class MachineFailed(message: String) extends Exception(message)

/** The machines that threads work on. What runs a program or reads a worktree does so there, in the plugin's own process: starting a
  * program from bb's server would hold up all of bb, on the server's machine too.
  *
  * A machine is named by bb's id for it, or None for the one the server is on.
  *
  * @param buildProgram the folder with the program that compiles
  */
final class Machines(bb: BbApi, buildProgram: String)(using ExecutionContext):
  private val client = bb.hosts.experimental_client(js.Dynamic.literal("contract" -> Calls.contract, "experimental_signals" -> Calls.signals))

  /** Who to tell of each build under way. */
  private val following = mutable.Map.empty[String, Progress => Unit]
  private val _ = client.experimental_onSignal(
    Calls.progressSignal,
    event =>
      val update = read[Calls.BuildProgress](event.payload.json.asInstanceOf[String])
      following.get(update.id).foreach(_(update.progress))
  )

  private lazy val servers: Future[String] = bb.sdk.system.config().toFuture.map(c => Dyn.str(c.primaryHostId))

  /** How this class names the machine to which bb gives the id: None for the server's own, and for an empty id. */
  def named(host: String): Future[Option[String]] = servers.map(own => Option.when(host.nonEmpty && host != own)(host))

  def call[I, O](machine: Option[String], what: Call[I, O], input: I): Future[O] =
    for
      host <- machine.fold(servers)(Future.successful)
      result <- client
        // The most that bb accepts here. A repository's commit hook can compile and test all of it.
        .call(what.name, js.Dynamic.literal("json" -> write(input)(using what.input)), js.Dynamic.literal("hostId" -> host, "timeoutMs" -> 30 * 60 * 1000))
        .toFuture
        .recover { case e => throw MachineFailed(e.getMessage) }
    yield read(result.json.asInstanceOf[String])(using what.output)

  private def runner(machine: Option[String]): Runner = (program, args, stdin, env) =>
    call(machine, Calls.run, Calls.Run(program, args, stdin, env)).map(done => Ran(done.code, Packed.content(done.out), done.err))

  def git(machine: Option[String], folder: String): Git = Git(runner(machine), folder)
  def git(place: Place): Git                            = git(place.repo.machine, place.folder)

  /** Git for what needs no worktree. */
  def git(repo: Repo): Git = git(repo.machine, repo.folder)

  def textOf(machine: Option[String], file: String): Future[String] =
    runner(machine).run("cat", Seq(file)).map(ran => if ran.code == 0 then ran.text else throw MachineFailed(ran.err.trim))

  /** The machines whose copy of the build program is known to be this one. */
  private val equipped = mutable.Set.empty[Option[String]]

  private def equip(machine: Option[String]): Future[Unit] =
    if equipped(machine) then Future.unit
    else
      val files = FileHash.filesIn(buildProgram).map(path => path -> Fs.readFileSync(s"$buildProgram/$path"))
      for
        needed <- call(machine, Calls.neededOfBuildProgram, files.map((path, content) => path -> FileHash.of(content)))
        _ <- Commits.inTurn(files.filter((path, _) => needed.contains(path)))((path, content) =>
          call(machine, Calls.saveOfBuildProgram, Calls.ProgramFile(path, content.applyDynamic("toString")("base64").asInstanceOf[String]))
        )
      yield equipped += machine

  def readSettings(text: String, pluginFolder: String): Future[Either[String, ProjectSettings]] =
    call(None, Calls.readSettings, Calls.ReadSettings(text, pluginFolder))

  /** Compiles what is in a folder, with `follow` told how far it is. */
  def compile(machine: Option[String], folder: String)(follow: Progress => Unit): Future[Calls.Compiled] =
    val id = js.Dynamic.global.crypto.randomUUID().asInstanceOf[String]
    following(id) = follow
    equip(machine).flatMap(_ => call(machine, Calls.compile, Calls.Compile(id, folder))).andThen(_ => following -= id)
