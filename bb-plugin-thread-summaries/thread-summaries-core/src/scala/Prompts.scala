package threadsummariescore

/** What a run is told about the thread it reads. */
final case class ThreadContext(id: String, title: String, project: String, parent: Option[ParentContext])

/** A subthread's parent: what it is called and, when it has one, its brief. */
final case class ParentContext(id: String, title: String, brief: Option[String])

/** What one run of a session (or one part of it) returns. */
final case class SessionOutput(summary: String, brief: String)

/** The prompts a summary run sends and how its answer is read. A run gets the thread's brief as context and returns
  * the session's summary and the brief brought up to date; a bootstrap run reads history from before the first
  * summarized session and returns only the brief.
  */
object Prompts:
  /** The most transcript one prompt carries; a longer session is read in parts, in time order. */
  val PartChars: Int = 250_000

  /** Words the brief is kept within. */
  val BriefWords: Int = 1500

  val System: String =
    """You write working notes about one thread of work in bb, a tool where the user directs AI coding agents; each
      |thread is one piece of work, and its transcript shows the user's messages, messages from other threads and from
      |bb, and what the agents did. Accuracy matters more than polish. Never invent facts. Answer in exactly the format
      |asked for, with nothing before or after it.""".stripMargin

  private val SummaryMarker = "===SUMMARY==="
  private val BriefMarker   = "===BRIEF==="

  private val BriefRules =
    s"""The brief is the thread's standing account of itself, at most $BriefWords words: what the thread is for, what
       |has been decided and done so far, and where it stood at the end of this transcript (what is left open, and
       |waiting on whom). Rewrite it whole; do not append a log to it. Keep what still matters from the old brief and
       |drop what no longer does.""".stripMargin

  private def header(thread: ThreadContext, brief: Option[String]): String =
    val parent = thread.parent.fold("") { p =>
      s"\nIt is a subthread of thread ${p.id} (\"${p.title}\")" +
        p.brief.fold(".")(b => s", whose brief is, as context only:\n<parent-brief>\n$b\n</parent-brief>")
    }
    s"""THREAD ${thread.id}: "${thread.title}" in project ${thread.project}.$parent
       |
       |The thread's brief so far, as CONTEXT ONLY (do not report it as activity):
       |<brief>
       |${brief.getOrElse("(none yet: this is the first of the thread's activity you are shown)")}
       |</brief>""".stripMargin

  private def partNote(part: Int, parts: Int): String =
    if parts == 1 then "" else s"\n(This is part $part of $parts of this session, in time order; cover this part only.)"

  /** The prompt for one session, or one part of it. `transcript` is the session's (or part's) entries. */
  def session(thread: ThreadContext, brief: Option[String], span: String, transcript: String, part: Int, parts: Int): String =
    s"""${header(thread, brief)}
       |
       |Below is everything that happened in this thread during one working session ($span).${partNote(part, parts)}
       |
       |Write two things.
       |
       |1. Working notes on this session, in time order, putting the time on each step: what the user asked or
       |decided; what agents investigated, built, tested, reviewed or sent; problems found and their causes; commits,
       |merge requests and releases named in the transcript; what was left open, and waiting on whom. Use as many
       |paragraphs as it takes to lose no detail. Report what the transcript says happened; do not judge whether it
       |shipped. Do not report the brief or anything from before this session except as brief context.
       |
       |2. The updated brief. $BriefRules
       |
       |Answer in exactly this format:
       |$SummaryMarker
       |<the working notes>
       |$BriefMarker
       |<the updated brief>
       |
       |THE SESSION:
       |$transcript""".stripMargin

  /** The prompt for a chunk of a thread's history from before its first summarized session. */
  def bootstrap(thread: ThreadContext, brief: Option[String], transcript: String): String =
    s"""${header(thread, brief)}
       |
       |Below is a stretch of the thread's earlier history, in time order. Bring the brief up to date with it.
       |$BriefRules
       |
       |Answer in exactly this format:
       |$BriefMarker
       |<the updated brief>
       |
       |THE HISTORY:
       |$transcript""".stripMargin

  /** The run's answer, or a description of what is wrong with it. */
  def parseSession(answer: String): Either[String, SessionOutput] =
    val s = answer.indexOf(SummaryMarker)
    val b = answer.indexOf(BriefMarker)
    if s < 0 || b < 0 || b < s then Left(s"the answer lacks $SummaryMarker followed by $BriefMarker")
    else
      val summary = answer.substring(s + SummaryMarker.length, b).trim
      val brief   = answer.substring(b + BriefMarker.length).trim
      if summary.isEmpty || brief.isEmpty then Left("the answer's summary or brief is empty")
      else Right(SessionOutput(summary, brief))

  def parseBrief(answer: String): Either[String, String] =
    val b = answer.indexOf(BriefMarker)
    if b < 0 then Left(s"the answer lacks $BriefMarker")
    else Some(answer.substring(b + BriefMarker.length).trim).filter(_.nonEmpty).toRight("the answer's brief is empty")

  /** Transcript blocks, each keyed and already rendered with its time, cut into parts of at most `maxChars` each, in
    * order. Each part comes with the key of its last block. A block longer than `maxChars` is cut short, so no part
    * is ever over.
    */
  def parts[K](blocks: Seq[(K, String)], maxChars: Int = PartChars): Vector[(K, String)] =
    blocks.foldLeft(Vector.empty[(K, String)]) { case (acc, (key, raw)) =>
      val block = if raw.length > maxChars then raw.take(maxChars - 20) + " …[cut]" else raw
      acc.lastOption match
        case Some((_, last)) if last.length + 1 + block.length <= maxChars => acc.init :+ (key -> (last + "\n" + block))
        case _                                                             => acc :+ (key -> block)
    }
