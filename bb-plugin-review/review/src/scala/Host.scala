package review

import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

@js.native
@JSImport("node:child_process", JSImport.Namespace)
private object ChildProcess extends js.Object:
  def spawn(file: String, args: js.Array[String], options: js.Any): Child = js.native

@js.native
trait Emitter extends js.Object:
  def on(event: String, listener: js.Function1[js.Dynamic, Unit]): Unit = js.native

@js.native
trait Stream extends Emitter:
  def setEncoding(name: String): Unit = js.native
  def end(text: String): Unit         = js.native

@js.native
trait Child extends Emitter:
  val stdin: Stream              = js.native
  val stdout: Stream             = js.native
  val stderr: Stream             = js.native
  def kill(signal: String): Unit = js.native

@js.native
@JSImport("node:fs", JSImport.Namespace)
object Fs extends js.Object:
  def existsSync(path: String): Boolean                     = js.native
  def readFileSync(path: String, encoding: String): String  = js.native
  def writeFileSync(path: String, text: String): Unit       = js.native
  def mkdirSync(path: String, options: js.Any): Unit        = js.native
  def symlinkSync(target: String, path: String): Unit       = js.native
  def mkdtempSync(prefix: String): String                   = js.native
  def rmSync(path: String, options: js.Any): Unit           = js.native

@js.native
@JSImport("node:os", JSImport.Namespace)
object Os extends js.Object:
  def tmpdir(): String  = js.native
  def homedir(): String = js.native

@js.native
@JSImport("node:url", JSImport.Namespace)
object Url extends js.Object:
  def fileURLToPath(url: js.Any): String = js.native

@js.native
@JSImport("node:buffer", "Buffer")
object Buffer extends js.Object:
  def concat(parts: js.Array[js.Dynamic]): js.Dynamic = js.native

/** A finished program. `out` is a Node Buffer. */
final case class Ran(code: Int, out: js.Dynamic, err: String):
  def text: String = out.applyDynamic("toString")("utf8").asInstanceOf[String]

object Programs:
  /** The exit code; -1 when a signal ended the program. */
  private def codeOf(code: js.Dynamic): Int = if code == null then -1 else code.asInstanceOf[Int]

  private def ownEnvAnd(more: Map[String, String], without: String => Boolean = _ => false): js.Dynamic =
    val all = js.Object.assign(js.Dynamic.literal().asInstanceOf[js.Object], js.Dynamic.global.process.env.asInstanceOf[js.Object]).asInstanceOf[js.Dynamic]
    js.Object.keys(all.asInstanceOf[js.Object]).filter(without).foreach(k => js.special.delete(all, k))
    more.foreach((k, v) => all.updateDynamic(k)(v))
    all

  private def decoded(chunks: js.Array[js.Dynamic]): String = Buffer.concat(chunks).applyDynamic("toString")("utf8").asInstanceOf[String]

  /** Runs a program to its end. Fails only when it can't be started; one that is stopped has the exit code -1.
    *
    * @param without which of bb's own environment variables it doesn't get
    * @param seconds after how long it is stopped
    */
  def run(
      program: String,
      args: Seq[String],
      stdin: String = "",
      env: Map[String, String] = Map.empty,
      folder: Option[String] = None,
      without: String => Boolean = _ => false,
      seconds: Option[Int] = None
  ): Future[Ran] =
    val done    = Promise[Ran]()
    val options = js.Dynamic.literal("env" -> ownEnvAnd(env, without))
    folder.foreach(options.updateDynamic("cwd")(_))
    seconds.foreach(s => options.updateDynamic("timeout")(s * 1000))
    val child = ChildProcess.spawn(program, js.Array(args*), options)
    val out   = js.Array[js.Dynamic]()
    val err   = js.Array[js.Dynamic]()
    child.stdout.on("data", chunk => { val _ = out.push(chunk) })
    child.stderr.on("data", chunk => { val _ = err.push(chunk) })
    child.on("error", e => { val _ = done.tryFailure(Exception(s"$program couldn't run: ${e.message}")) })
    child.on("close", code => { val _ = done.trySuccess(Ran(codeOf(code), Buffer.concat(out), decoded(err))) })
    // A program that ends without reading its input closes the pipe, which isn't a failure of its own.
    child.stdin.on("error", _ => ())
    child.stdin.end(stdin)
    done.future

  /** Starts a program that prints lines. `ended` gets the exit code, or -1 when a signal ended it or it couldn't start. */
  def lines(program: String, args: Seq[String], folder: String, env: Map[String, String], line: String => Unit)(ended: (Int, String) => Unit): Child =
    val child   = ChildProcess.spawn(program, js.Array(args*), js.Dynamic.literal("cwd" -> folder, "env" -> ownEnvAnd(env)))
    var partial = ""
    var err     = ""
    var over    = false
    def end(code: Int, message: String): Unit = if !over then { over = true; ended(code, message) }
    child.stdout.setEncoding("utf8")
    child.stderr.setEncoding("utf8")
    child.stdout.on(
      "data",
      chunk => {
        val parts = (partial + chunk.asInstanceOf[String]).split("\n", -1)
        partial = parts.last
        parts.init.foreach(line)
      }
    )
    child.stderr.on("data", chunk => err = (err + chunk.asInstanceOf[String]).takeRight(20000))
    child.on("error", e => end(-1, e.message.toString))
    child.on("close", code => end(codeOf(code), err))
    child.stdin.end("")
    child
