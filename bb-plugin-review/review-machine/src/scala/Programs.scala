package review

import scala.concurrent.{Future, Promise}
import scala.scalajs.js

/** A finished program. `out` is a Node Buffer. */
final case class Ran(code: Int, out: js.Dynamic, err: String):
  def text: String = out.applyDynamic("toString")("utf8").asInstanceOf[String]

/** Runs programs on one machine. */
trait Runner:
  /** Runs a program to its end. Fails when it couldn't be started or followed to its end; one that a signal ended has the exit code -1. */
  def run(program: String, args: Seq[String], stdin: String = "", env: Map[String, String] = Map.empty): Future[Ran]

object Programs:
  /** The exit code; -1 when a signal ended the program. */
  private def codeOf(code: js.Dynamic): Int = if code == null then -1 else code.asInstanceOf[Int]

  private def ownEnvAnd(more: Map[String, String], without: String => Boolean = _ => false): js.Dynamic =
    val all = js.Object.assign(js.Dynamic.literal().asInstanceOf[js.Object], js.Dynamic.global.process.env.asInstanceOf[js.Object]).asInstanceOf[js.Dynamic]
    js.Object.keys(all.asInstanceOf[js.Object]).filter(without).foreach(k => js.special.delete(all, k))
    more.foreach((k, v) => all.updateDynamic(k)(v))
    all

  private def decoded(chunks: js.Array[js.Dynamic]): String = Buffer.concat(chunks).applyDynamic("toString")("utf8").asInstanceOf[String]

  /** The machine this code runs on.
    *
    * @param stop an AbortSignal that stops the programs
    */
  def here(stop: js.Any): Runner = (program, args, stdin, env) => run(program, args, stop, stdin, env)

  /** Runs a program to its end. Fails when it can't be started or `stop` is aborted; one that is otherwise stopped has the exit code -1.
    *
    * @param without which of bb's own environment variables it doesn't get
    * @param seconds after how long it is stopped
    */
  def run(
      program: String,
      args: Seq[String],
      stop: js.Any,
      stdin: String = "",
      env: Map[String, String] = Map.empty,
      folder: Option[String] = None,
      without: String => Boolean = _ => false,
      seconds: Option[Int] = None
  ): Future[Ran] =
    val done    = Promise[Ran]()
    val options = js.Dynamic.literal("env" -> ownEnvAnd(env, without), "signal" -> stop)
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
  def lines(program: String, args: Seq[String], stop: js.Any, folder: String, env: Map[String, String], line: String => Unit)(ended: (Int, String) => Unit): Unit =
    val child   = ChildProcess.spawn(program, js.Array(args*), js.Dynamic.literal("cwd" -> folder, "env" -> ownEnvAnd(env), "signal" -> stop))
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
