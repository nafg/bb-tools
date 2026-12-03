package threadsummaries

import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

@js.native
@JSImport("node:child_process", JSImport.Namespace)
private object ChildProcess extends js.Object:
  def spawn(command: String, args: js.Array[String], options: js.Any): js.Dynamic = js.native

@js.native
@JSImport("node:os", JSImport.Namespace)
private object Os extends js.Object:
  def tmpdir(): String = js.native

/** The model a run uses: the `claude` CLI on this machine, with no tools, MCP servers, settings or saved session, so a
  * call is close to a bare model call and leaves nothing behind.
  */
final case class Model(claudePath: String, model: String, effort: Option[String], timeoutMs: Long):
  /** The model's answer to `prompt` under `system`, or a failure with what the CLI said. */
  def ask(system: String, prompt: String): Future[String] =
    val done = Promise[String]()
    val args = js.Array(
      "-p", "--model", model, "--tools", "", "--strict-mcp-config", "--setting-sources", "",
      "--no-session-persistence", "--disable-slash-commands", "--system-prompt", system
    ) ++ effort.fold(js.Array[String]())(e => js.Array("--effort", e))
    val child = ChildProcess.spawn(
      claudePath,
      args,
      js.Dynamic.literal("cwd" -> Os.tmpdir(), "timeout" -> timeoutMs.toDouble)
    )
    val out = new StringBuilder
    val err = new StringBuilder
    child.stdout.on("data", (chunk: js.Dynamic) => { out ++= chunk.toString(); () })
    child.stderr.on("data", (chunk: js.Dynamic) => { err ++= chunk.toString(); () })
    child.on("error", (e: js.Dynamic) => { done.tryFailure(new RuntimeException(s"could not run $claudePath: ${e.message}")); () })
    child.on("close", (code: js.Dynamic, signal: js.Dynamic) => {
      val text = out.toString.trim
      if js.typeOf(code) == "number" && code.asInstanceOf[Double] == 0 && text.nonEmpty then done.trySuccess(text)
      else
        val why = if signal != null && !js.isUndefined(signal) then s"stopped by $signal" else s"exit $code"
        done.tryFailure(new RuntimeException(s"claude ($model) failed, $why: ${err.toString.trim.takeRight(400)} ${text.takeRight(400)}"))
      ()
    })
    child.stdin.end(prompt)
    done.future
