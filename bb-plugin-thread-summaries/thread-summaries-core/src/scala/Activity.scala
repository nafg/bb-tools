package threadsummariescore

/** Who wrote a message that started or steered a turn. */
enum Sender:
  /** The user. */
  case User
  /** Another thread's agent, telling this thread something. */
  case Thread(id: String)
  /** bb itself: a child's outcome, an automation, a subscription, a nudge. `label` says which, as bb tags it. */
  case Bb(label: String)
  /** A plugin, which bb names: an email arriving, an automatic review, or something the user did through it. */
  case Plugin(id: String)

/** One thing an agent did, as much of it as a summary needs. */
enum Work:
  case Reply(text: String)
  /** A shell command, with its output when that output is evidence of a commit, push, merge request or release. */
  case Command(command: String, evidence: Option[String])
  case Tool(name: String, arguments: String)
  case Edit(paths: Vector[String])
  case WebSearch(query: String)
  case WebFetch(url: String)
  /** A subagent's run, with its final report. */
  case Subagent(label: String, report: String)
  case Plan(steps: Vector[String])

/** One entry of a thread's activity, in the order bb recorded it. `at` is epoch milliseconds. */
enum Activity(val seq: Long, val at: Long):
  case Message(override val seq: Long, override val at: Long, from: Sender, text: String) extends Activity(seq, at)
  /** `nested` when a subagent did it, inside the turn's own work. */
  case Done(override val seq: Long, override val at: Long, work: Work, nested: Boolean) extends Activity(seq, at)

object Activity:
  /** Commands whose output names what was committed, pushed, merged or released. */
  val Evidence = """\b(git (commit|push|tag|merge)|glab|gh (pr|release)|mill .*publish|release)\b""".r

  private def clip(text: String, limit: Int): String =
    val t = text.trim
    if t.length <= limit then t else t.take(limit) + s" …[${t.length - limit} more chars]"

  private def oneLine(text: String): String = text.replace("\n", " ⏎ ")

  private val UserLabel = "USER"

  /** What the user wrote, when `rendered` is a message of theirs as [[render]] writes it. */
  def userText(rendered: String): Option[String] =
    Option.when(rendered.startsWith(s"$UserLabel:\n"))(rendered.drop(UserLabel.length + 2))

  /** The entry as one block of transcript text, without its time. */
  def render(activity: Activity): String = activity match
    case Message(_, _, from, text) =>
      val who = from match
        case Sender.User       => UserLabel
        case Sender.Thread(id) => s"MESSAGE FROM THREAD $id"
        case Sender.Bb(label)  => s"BB ($label)"
        case Sender.Plugin(id) => s"MESSAGE FROM PLUGIN $id"
      s"$who:\n${clip(text, 5000)}"
    case Done(_, _, work, nested) =>
      val text = work match
        case Work.Reply(t)              => "AGENT: " + clip(t, 6000)
        case Work.Command(c, evidence)  =>
          "$ " + oneLine(clip(c, 300)) + evidence.filter(_.trim.nonEmpty).fold("")(o => "\n    → " + clip(o, 400).replace("\n", "\n    "))
        case Work.Tool(name, args)      => s"[tool $name] " + clip(args, 250)
        case Work.Edit(paths)           => "[edited] " + clip(paths.mkString(", "), 300)
        case Work.WebSearch(query)      => "[searched the web] " + clip(query, 200)
        case Work.WebFetch(url)         => "[read] " + clip(url, 200)
        case Work.Subagent(label, rep)  => s"[subagent: $label] reported:\n" + clip(rep, 3000)
        case Work.Plan(steps)           => "[plan] " + clip(steps.mkString("; "), 400)
      if nested then "  ↳ " + text.replace("\n", "\n    ") else text
