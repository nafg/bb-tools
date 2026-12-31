package reviewbuild

import reviewcore.{BuildEvent, Diagnostic}

import ch.epfl.scala.bsp4j
import ch.epfl.scala.bsp4j.*
import org.eclipse.lsp4j.jsonrpc.Launcher

import java.net.URI
import java.nio.file.{Files, Path}
import java.util.concurrent.{CompletableFuture, Executors, TimeUnit}
import scala.jdk.CollectionConverters.*

private trait Server extends bsp4j.BuildServer, ScalaBuildServer

/** @param semanticDbFolders where the compiler may have put each module's SemanticDB */
final case class Compiled(ok: Boolean, semanticDbFolders: List[Path])

object BuildServer:
  /** What turns SemanticDB on in the build servers that support being asked. */
  private val SemanticDbVersion = "4.17.4"

  /** The versions Bloop may use the SemanticDB compiler plugin with: it wants to be told, and leaves the others without SemanticDB. */
  private val ScalaVersions =
    (0 to 30).toList.flatMap(n => List(s"2.12.$n", s"2.13.$n")) ++ (0 to 9).flatMap(minor => (0 to 9).map(patch => s"3.$minor.$patch"))

  private val ScalaTwoTarget = "-P:semanticdb:targetroot:"

  /** The command that starts the build server of the project in `root`. */
  def find(root: Path): List[String] =
    def has(names: String*) = names.exists(n => Files.exists(root.resolve(n)))
    if has("build.mill", "build.mill.yaml", "build.mill.scala", "build.sc") then List(if has("mill") then "./mill" else "mill", "--bsp")
    else if has("bleep.yaml") then List("bleep", "bsp")
    else if has("build.sbt") then List("sbt", "-Dsbt.color=false", "bsp")
    else throw IllegalArgumentException(s"$root has no build.mill, bleep.yaml or build.sbt, so its build server's command has to be given")

  def compile(root: Path, command: List[String], emit: BuildEvent => Unit): Compiled =
    val millBefore = MillServer.in(root)
    val process = ProcessBuilder(command.asJava).directory(root.toFile).start()
    // Bleep 0.0.14's build server, when it ends in any orderly way, stops the compile server that all other Bleep builds on the machine
    // are using. That includes ending because this program did, hence the hook.
    val stopsSharedServer = command.exists(_.split('/').last == "bleep")
    // The compile server itself is among the descendants when this build was the first to need it.
    def kill(): Unit = (process.descendants().toList.asScala.toList :+ process.toHandle)
      .filter(p => p.pid == process.pid || p.info.command.map(_.split('/').last.startsWith("bleep")).orElse(false))
      .foreach { p => val _ = p.destroyForcibly() }
    if stopsSharedServer then Runtime.getRuntime.addShutdownHook(Thread(() => kill()))
    val log = Thread(() => scala.io.Source.fromInputStream(process.getErrorStream, "UTF-8").getLines().foreach(l => emit(BuildEvent.Log(l))))
    log.setDaemon(true)
    log.start()
    val client = Client(root, emit)
    val pool   = Executors.newCachedThreadPool()
    val launcher = Launcher
      .Builder[Server]()
      .setRemoteInterface(classOf[Server])
      .setInput(process.getInputStream)
      .setOutput(process.getOutputStream)
      .setLocalService(client)
      .setExecutorService(pool)
      .create()
    launcher.startListening()
    val server = launcher.getRemoteProxy
    // A server that ends without answering would leave a request waiting for ever.
    val ended = process.onExit().thenApply[Nothing](p => throw RuntimeException(s"${command.mkString(" ")} ended with exit code ${p.exitValue}"))
    def await[A](answer: CompletableFuture[A]): A =
      try CompletableFuture.anyOf(answer, ended).get().asInstanceOf[A]
      catch case e: java.util.concurrent.ExecutionException => throw RuntimeException(e.getCause.getMessage, e.getCause)

    try
      // Bloop, and Bleep's own compile server, turn SemanticDB on only for clients they know by name.
      val hello = InitializeBuildParams("Metals", "0.1.0", "2.1.1", root.toUri.toString, BuildClientCapabilities(List("scala", "java").asJava))
      hello.setData(java.util.Map.of("semanticdbVersion", SemanticDbVersion, "supportedScalaVersions", ScalaVersions.asJava))
      val _ = await(server.buildInitialize(hello))
      server.onBuildInitialized()
      // The module Mill makes of the build definition itself isn't the project's code.
      val targets = await(server.workspaceBuildTargets()).getTargets.asScala.toList
        .filter(t => t.getCapabilities.getCanCompile && t.getLanguageIds.contains("scala") && !t.getId.getUri.contains("mill-build"))
      client.names = targets.map(t => t.getId -> Option(t.getDisplayName).getOrElse(t.getId.getUri)).toMap
      val ids     = targets.map(_.getId).asJava
      val result  = await(server.buildTargetCompile(CompileParams(ids)))
      val folders = await(server.buildTargetScalacOptions(ScalacOptionsParams(ids))).getItems.asScala.toList.flatMap { item =>
        val options = item.getOptions.asScala.toList
        Path.of(URI(item.getClassDirectory)) ::
          options.zip(options.drop(1)).collect { case ("-semanticdb-target", folder) => Path.of(folder) } :::
          options.filter(_.startsWith(ScalaTwoTarget)).map(o => Path.of(o.stripPrefix(ScalaTwoTarget)))
      }
      if !stopsSharedServer then
        // Some servers end without answering this.
        val _ = server.buildShutdown().handle((_, _) => server.onBuildExit())
      Compiled(result.getStatusCode == StatusCode.OK, folders)
    finally
      if stopsSharedServer then kill()
      else if !process.waitFor(5, TimeUnit.SECONDS) then process.destroy()
      if command.head.split('/').last == "mill" then MillServer.stop(root, command.head, keep = millBefore)
      val _ = pool.shutdownNow()

/** Turns what the build server says while it compiles into events. */
private final class Client(root: Path, emit: BuildEvent => Unit) extends BuildClient:
  @volatile var names: Map[BuildTargetIdentifier, String] = Map.empty

  private def nameOf(data: Any): Option[String] = data match
    case o: com.google.gson.JsonObject if o.has("target") =>
      val uri = o.getAsJsonObject("target").get("uri").getAsString
      Some(names.getOrElse(BuildTargetIdentifier(uri), uri.split('/').last))
    case _ => None

  /** The module of each task under way: a progress report need not name it again. */
  private val modules = java.util.concurrent.ConcurrentHashMap[String, String]()

  /** What was last said of each module, since a build server repeats itself. */
  private val percents = java.util.concurrent.ConcurrentHashMap[String, Int]()

  override def onBuildTaskStart(params: TaskStartParams): Unit =
    nameOf(params.getData).foreach { name =>
      modules.put(params.getTaskId.getId, name)
      emit(BuildEvent.Progress(name, None))
    }

  override def onBuildTaskProgress(params: TaskProgressParams): Unit =
    for
      name  <- Option(modules.get(params.getTaskId.getId)).orElse(nameOf(params.getData))
      total <- Option(params.getTotal).map(_.longValue).filter(_ > 0)
      done  <- Option(params.getProgress).map(_.longValue)
      percent = (100 * done / total).toInt.min(100)
      if percents.put(name, percent) != percent
    do emit(BuildEvent.Progress(name, Some(percent)))

  override def onBuildTaskFinish(params: TaskFinishParams): Unit =
    Option(modules.remove(params.getTaskId.getId)).foreach(name => emit(BuildEvent.Progress(name, Some(100))))

  override def onBuildPublishDiagnostics(params: PublishDiagnosticsParams): Unit =
    val file = Path.of(URI(params.getTextDocument.getUri))
    val path = if file.startsWith(root) then root.relativize(file).toString else file.toString
    params.getDiagnostics.asScala.foreach { d =>
      val severity = Option(d.getSeverity).fold("error")(_.toString.toLowerCase)
      emit(BuildEvent.Found(Diagnostic(severity, path, d.getRange.getStart.getLine + 1, d.getMessage)))
    }

  override def onBuildLogMessage(params: LogMessageParams): Unit             = emit(BuildEvent.Log(params.getMessage))
  override def onBuildShowMessage(params: ShowMessageParams): Unit           = emit(BuildEvent.Log(params.getMessage))
  override def onBuildTargetDidChange(params: DidChangeBuildTarget): Unit    = ()
