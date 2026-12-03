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

/** What one call cost: tokens, the CLI's list-price estimate, and the account's 7-day utilization (0 to 1) as the call
  * left it, when the CLI reported one.
  */
final case class Usage(
  inputTokens: Long,
  cacheReadTokens: Long,
  cacheCreationTokens: Long,
  outputTokens: Long,
  costUsd: Double,
  weekUtilization: Option[Double])

final case class Answer(text: String, usage: Usage)

/** The model a run uses: the `claude` CLI on this machine, with no tools, MCP servers, settings or saved session, so a
  * call is close to a bare model call and leaves nothing behind.
  */
final case class Model(claudePath: String, model: String, effort: Option[String], timeoutMs: Long):
  /** The model's answer to `prompt` under `system`, or a failure with what the CLI said. */
  def ask(system: String, prompt: String): Future[Answer] =
    val done = Promise[Answer]()
    val args = js.Array(
      "-p", "--model", model, "--tools", "", "--strict-mcp-config", "--setting-sources", "",
      "--no-session-persistence", "--disable-slash-commands", "--output-format", "json", "--system-prompt", system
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
      val answer = if js.typeOf(code) == "number" && code.asInstanceOf[Double] == 0 then parse(text) else None
      answer match
        case Some(a) => done.trySuccess(a)
        case None    =>
          val why = if signal != null && !js.isUndefined(signal) then s"stopped by $signal" else s"exit $code"
          done.tryFailure(new RuntimeException(s"claude ($model) failed, $why: ${err.toString.trim.takeRight(400)} ${text.takeRight(400)}"))
      ()
    })
    child.stdin.end(prompt)
    done.future

  /** The CLI's JSON output: a list of messages ending in a `result`; a `rate_limit_event` carries the 7-day window.
    * None for output of any other shape.
    */
  private def parse(output: String): Option[Answer] =
    scala.util.Try(read(js.JSON.parse(output).asInstanceOf[js.Array[js.Dynamic]].toVector)).toOption.flatten

  private def read(messages: Vector[js.Dynamic]): Option[Answer] =
    def num(v: js.Dynamic): Double = if js.typeOf(v) == "number" then v.asInstanceOf[Double] else 0
    val week = messages.reverseIterator.filter(m => m.`type`.asInstanceOf[Any] == "rate_limit_event").flatMap { m =>
      val w = m.rate_limit_info.unifiedWindows.asInstanceOf[js.UndefOr[js.Dynamic]].toOption.flatMap(u =>
        u.seven_day.asInstanceOf[js.UndefOr[js.Dynamic]].toOption
      )
      w.filter(x => js.typeOf(x.utilization) == "number").map(x => num(x.utilization))
    }.nextOption()
    messages.find(m => m.`type`.asInstanceOf[Any] == "result" && m.is_error.asInstanceOf[Any] != true).flatMap { r =>
      Option(r.result).filter(v => js.typeOf(v) == "string").map(_.asInstanceOf[String].trim).filter(_.nonEmpty).map { text =>
        val u = r.usage
        Answer(
          text,
          Usage(num(u.input_tokens).toLong, num(u.cache_read_input_tokens).toLong, num(u.cache_creation_input_tokens).toLong, num(u.output_tokens).toLong, num(r.total_cost_usd), week)
        )
      }
    }
