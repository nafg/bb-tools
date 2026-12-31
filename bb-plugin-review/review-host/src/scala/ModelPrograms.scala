package review

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** The models' own programs on this machine. */
object ModelPrograms:
  private val Seconds  = 150
  private val GitReads = List("show", "log", "grep", "ls-tree", "diff", "cat-file").map(c => s"git $c")

  /** @see [[Calls.ask]] */
  def ask(question: Calls.Ask, stop: js.Any)(using ExecutionContext): Future[ujson.Value] =
    import question.*
    val Array(model, effort) = choice.split(" ") match
      case words @ Array(_, _) => words
      case _                   => throw Exception(s"\"$choice\" has to be a model and an effort")
    val files = Fs.mkdtempSync(s"${Os.tmpdir()}/bb-review-")
    def start(program: String, args: Seq[String], stdin: String) =
      // With these variables a program would take itself for a part of the thread or session that bb was started from.
      Programs.run(program, args, stop, stdin, folder = Some(folder), without = name => name.startsWith("BB_") || name.startsWith("CLAUDE"), seconds = Some(Seconds)).map { ran =>
        if ran.code == 0 then ran.text
        else if ran.code == -1 then throw Exception(s"it took more than $Seconds seconds")
        else throw Exception(Option(ran.err.trim).filter(_.nonEmpty).getOrElse(ran.text.trim).takeRight(300))
      }
    val answer =
      if model.startsWith("gemini") then
        Fs.writeFileSync(s"$files/settings.json", ujson.write(ujson.Obj("permissions" -> ujson.Obj("allow" -> GitReads.map(c => s"command($c)")))))
        start(
          "agy",
          Seq("-p", prompt, "--model", s"$model-$effort", "--sandbox", "--settings", s"$files/settings.json", "--output-format", "json", "--json-schema", schema),
          ""
        ).map(ujson.read(_)("structured_output"))
      else if model.startsWith("gpt") then
        Fs.writeFileSync(s"$files/schema.json", schema)
        start(
          "codex",
          Seq("exec", "--ignore-user-config", "--ephemeral", "-s", "read-only", "-m", model, "-c", s"model_reasoning_effort=$effort") ++
            Seq("--output-schema", s"$files/schema.json", "-o", s"$files/answer.json", "-"),
          prompt
        ).map(_ => ujson.read(Fs.readFileSync(s"$files/answer.json", "utf8")))
      else
        start(
          "claude",
          Seq("-p", "--safe-mode", "--strict-mcp-config", "--permission-mode", "dontAsk", "--no-session-persistence", "--model", model, "--effort", effort) ++
            Seq("--tools", "Bash", "--allowedTools") ++ GitReads.map(c => s"Bash($c:*)") ++ Seq("--output-format", "json", "--json-schema", schema),
          prompt
        ).map { out =>
          ujson.read(out) match
            // What it prints when the user's settings turn verbose on
            case ujson.Arr(events) => events.find(_("type").str == "result").getOrElse(throw Exception("it gave no result"))("structured_output")
            case result            => result("structured_output")
        }
    answer.andThen(_ => Fs.rmSync(files, js.Dynamic.literal("force" -> true, "recursive" -> true)))
