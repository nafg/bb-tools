package review

import reviewcore.{BuildEvent, Diagnostic, ProjectSettings}
import upickle.default.read

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js

/** This machine's copy of the program that compiles, see the project review-build. */
final class BuildProgram(root: String):
  /** @see [[Calls.neededOfBuildProgram]] */
  def needed(files: Vector[(String, String)]): Vector[String] =
    val wanted = files.toMap
    val have =
      if !Fs.existsSync(root) then Set.empty[String]
      else FileHash.filesIn(root).filter { path =>
        val same = wanted.get(path).contains(FileHash.of(Fs.readFileSync(s"$root/$path")))
        if !same then Fs.rmSync(s"$root/$path", js.Dynamic.literal())
        same
      }.toSet
    files.map(_._1).filterNot(have)

  def save(file: Calls.ProgramFile): Unit =
    val path = s"$root/${file.path}"
    Fs.mkdirSync(path.split('/').init.mkString("/"), js.Dynamic.literal("recursive" -> true))
    Fs.writeFileSync(path, Buffer.from(file.content, "base64"))

  /** @see [[Calls.compile]] */
  def compile(folder: String, stop: js.Any)(report: Progress => Unit)(using ExecutionContext): Future[Calls.Compiled] =
    // mise refuses the settings of a folder it hasn't seen, and each worktree is one.
    val env = Map("MISE_TRUSTED_CONFIG_PATHS" -> folder)
    BuildProgram.java(folder, env, stop).flatMap(compile(_, folder, env, stop)(report))

  private def compile(java: String, folder: String, env: Map[String, String], stop: js.Any)(report: Progress => Unit)(using ExecutionContext): Future[Calls.Compiled] =
    val files    = Fs.mkdtempSync(s"${Os.tmpdir()}/bb-review-")
    val index    = s"$files/index.ndjson"
    val found    = Vector.newBuilder[Diagnostic]
    val ended    = Promise[Either[String, Boolean]]()
    var progress = Progress(Vector.empty, 0)
    var reported = 0.0
    // A build tool can report hundreds of times a second.
    def reportNowAndThen() = if js.Date.now() - reported > 250 then { reported = js.Date.now(); report(progress) }
    Programs.lines(
      java,
      Seq("-cp", s"$root/lib/*", "reviewbuild.main", folder, index),
      stop,
      folder,
      env,
      line =>
        scala.util.Try(read[BuildEvent](line)).getOrElse(BuildEvent.Log(line)) match
          case BuildEvent.Progress(module, percent) =>
            progress = progress.copy(modules = progress.modules.filterNot(_._1 == module) :+ (module -> percent))
            reportNowAndThen()
          case BuildEvent.Found(diagnostic) =>
            found += diagnostic
            progress = progress.copy(problems = progress.problems + 1)
            reportNowAndThen()
          case BuildEvent.Log(_)         => ()
          case BuildEvent.Done(ok, _)    => { val _ = ended.trySuccess(Right(ok)) }
          case BuildEvent.Failed(reason) => { val _ = ended.trySuccess(Left(reason)) }
    ) { (code, err) =>
      val _ = ended.trySuccess(Left(s"the build program ended with exit code $code: ${err.trim.linesIterator.toList.lastOption.getOrElse("")}"))
    }
    ended.future
      .map(result => Calls.Compiled(result, found.result().distinct, if result == Right(true) then Packed(Fs.readFileSync(index)) else ""))
      .andThen(_ => Fs.rmSync(files, js.Dynamic.literal("force" -> true, "recursive" -> true)))

object BuildProgram:
  /** A Java that can run the program: the one PATH leads to in the folder if it isn't too old, else one from mise, which installs it the first time. Only
    * the program itself runs with it: PATH and JAVA_HOME stay as they are, so the build tool it starts finds the Java it always does.
    */
  private def java(folder: String, env: Map[String, String], stop: js.Any)(using ExecutionContext): Future[String] =
    def version(ran: Ran) = """version "(\d+)""".r.findFirstMatchIn(ran.err).fold(0)(_.group(1).toInt)
    def mise(args: String*) = Programs.run("mise", args, stop).map(ran => if ran.code == 0 then ran.text.trim else throw Exception(s"mise ${args.mkString(" ")} failed: ${ran.err.trim}"))
    Programs.run("java", Seq("-version"), stop, env = env, folder = Some(folder)).map(version).recover { case _ => 0 }.flatMap {
      case found if found >= 17 => Future.successful("java")
      case _                    => mise("install", "java@21").flatMap(_ => mise("where", "java@21")).map(_ + "/bin/java")
    }

  /** @see [[Calls.readSettings]] */
  def readSettings(from: Calls.ReadSettings, stop: js.Any)(using ExecutionContext): Future[Either[String, ProjectSettings]] =
    import from.pluginFolder
    for
      java <- java(pluginFolder, Map.empty, stop)
      // The plugin's folder is there for the defaults that the text includes.
      ran <- Programs.run(java, Seq("-cp", s"$pluginFolder/build-program/lib/*:$pluginFolder", "reviewbuild.settings"), stop, from.text)
    yield if ran.code == 0 then read[Either[String, ProjectSettings]](ran.text) else throw Exception(s"the program that reads settings failed: ${ran.err.trim.takeRight(1000)}")
