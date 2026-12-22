package threadsummariescore

/** What a run is told about the thread it reads. */
final case class ThreadContext(id: String, title: String, project: String, parent: Option[ParentContext])

/** A subthread's parent: what it is called and, when it has one, its brief. */
final case class ParentContext(id: String, title: String, brief: Option[String])

/** A stretch of the user's attention to write a line for: when it was, and what the user wrote during it. */
final case class StretchToDescribe(span: String, userMessages: Vector[String])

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

  private val InvoiceRules: String =
    """The client pays for the work but does not read the code. Say what the work means for them or their users (a bug
      |fixed, a feature added or changed, a risk removed, a problem found, a decision made) in words they would use.
      |Never use names from the code (classes, functions, files, settings, libraries, tests) or counts of code changes;
      |a merge request or task number may be named. Work the client would not notice, such as restructuring code or
      |tests, gets one plain phrase saying what it was for (for example "simplified the server's startup code so later
      |changes are safer"), not a phrase per change.
      |
      |Write it as the work itself, with no actor: never mention the developer, the agent, threads, tools, reviews, who
      |asked or agreed to what, or internal steps such as rebasing, branches, worktrees, rebuilding or retrying. Leave
      |out open questions and next steps.""".stripMargin

  /** The prompt for the lines of a session's stretches. They are written from the session's `summary`, not from its
    * transcript, so that they cannot say anything the summary does not; None when nothing happened in the thread
    * during the session and the user only looked at it.
    */
  def stretchLines(thread: ThreadContext, brief: Option[String], summary: Option[String], stretches: Vector[StretchToDescribe]): String =
    val items = stretches.zipWithIndex.map { (s, i) =>
      val wrote =
        if s.userMessages.isEmpty then "  (the user wrote nothing here: they were reading, or talking to another thread)"
        else s.userMessages.map(m => s"  - The user wrote: ${m.replaceAll("\\s+", " ").take(UserMessageChars)}").mkString("\n")
      s"Stretch ${i + 1}, ${s.span}:\n$wrote"
    }
    s"""${header(thread, brief)}
       |
       |Below are working notes on one working session in this thread, with the time of each step, and then the
       |stretches of that session during which the user, a developer, gave the thread their attention.
       |
       |For each stretch, write the line of a client's invoice for it: what that attention produced. Work that agents
       |did after a stretch counts toward the stretch whose request set it going. One or two sentences, at most 300
       |characters, in plain past tense.
       |
       |$InvoiceRules Do not claim more than the notes say: work that was only planned or
       |investigated is not done.
       |
       |A result is claimed once, in the stretch it belongs to. A stretch in which the user wrote nothing, or that the
       |notes say nothing about, was still spent on this work: name in a few words the piece of work nearest to it in
       |time, as work that went on (for example "Continued work on the missing search results"). Never write that
       |nothing was done or changed.
       |
       |Answer with one line of text per stretch, every stretch in order, in exactly this format:
       |${stretches.indices.map(i => s"${lineMarker(i + 1)} <the line>").mkString("\n")}
       |
       |THE SESSION'S NOTES:
       |${summary.getOrElse("(nothing happened in this thread during the session; the user only looked at it)")}
       |
       |THE STRETCHES:
       |${items.mkString("\n\n")}""".stripMargin

  /** How much of one of the user's messages the prompt for stretch lines quotes. */
  private val UserMessageChars = 600

  private def lineMarker(number: Int): String = s"===LINE $number==="

  /** The answer's lines, one for each of the `count` stretches. */
  def parseStretchLines(answer: String, count: Int): Either[String, Vector[String]] =
    val starts = (1 to count).toVector.map(n => answer.indexOf(lineMarker(n)))
    if starts.contains(-1) || starts != starts.sorted then Left(s"the answer lacks a line for each of the $count stretches, in order")
    else
      val lines = starts.zip(starts.drop(1) :+ answer.length).zipWithIndex.map { case ((start, end), i) =>
        answer.substring(start + lineMarker(i + 1).length, end).replaceAll("\\s+", " ").trim
      }
      Either.cond(lines.forall(_.nonEmpty), lines, "one of the answer's lines is empty")

  private def dayMarker(day: String): String = s"===DAY $day==="

  /** The prompt for the notes of each day's time entry, from the lines of that day's stretches in order. */
  def dayNotes(days: Vector[(String, Vector[String])]): String =
    s"""Below are days of work done for a client, each with the invoice line of every stretch of work that day. For each
       |day, write the notes of its time entry as the client will read them: one paragraph of at most 450 characters, in
       |plain past tense, that tells what was accomplished that day. Put first what the client or their users would
       |notice, group the rest by what it was for, and drop repetition. Say only what the lines say.
       |
       |$InvoiceRules
       |
       |Answer in exactly this format:
       |${days.map((day, _) => s"${dayMarker(day)}\n<the notes>").mkString("\n")}
       |
       |THE DAYS:
       |${days.map((day, lines) => s"Day $day:\n" + lines.map("  - " + _).mkString("\n")).mkString("\n\n")}""".stripMargin

  /** The answer's notes, by day. */
  def parseDayNotes(answer: String, days: Vector[String]): Either[String, Map[String, String]] =
    val starts = days.map(day => day -> answer.indexOf(dayMarker(day)))
    starts.collectFirst { case (day, -1) => day } match
      case Some(day) => Left(s"the answer lacks notes for $day")
      case None      =>
        val notes = starts.map { (day, start) =>
          val end = starts.map(_._2).filter(_ > start).minOption.getOrElse(answer.length)
          day -> answer.substring(start + dayMarker(day).length, end).replaceAll("\\s+", " ").trim
        }
        notes.find(_._2.isEmpty).fold(Right(notes.toMap))((day, _) => Left(s"the answer's notes for $day are empty"))

  /** The most a time entry's notes may hold: Zoho's limit. */
  val EntryNotesMax: Int = 500

  private def entryMarker(stretches: Vector[Int]): String = s"===ENTRY ${stretches.mkString(", ")}==="

  /** What `dayEntries` is asked under: the user waits for its answer. */
  val EntriesSystem: String =
    "You prepare a client's invoice. Answer in exactly the format asked for, with nothing before or after it."

  /** The prompt for the time entries of each day: the day's stretches, numbered from 1 in order, grouped into one entry
    * per piece of work. The lines already are what a client may read, so notes are asked for only where an entry joins
    * several, which keeps the answer short.
    */
  def dayEntries(days: Vector[(String, Vector[WorkedStretch])]): String =
    def numbered(stretches: Vector[WorkedStretch]) =
      stretches.zipWithIndex.map((s, i) => s"  ${i + 1}. ${if s.underAMinute then "(under a minute) " else ""}${s.line}").mkString("\n")
    s"""Below are the invoice lines of the stretches of work done for a client on each day, numbered. Group each day's
       |stretches into time entries, so the client can see what the different things done were: stretches that were the
       |same piece of work go in one entry, different work in separate entries. Every stretch goes in exactly one entry.
       |A stretch marked "(under a minute)" is too short for an entry of its own: put it in the day's entry it has most to
       |do with, and have that entry's notes say what it was too, without saying how long it took.
       |
       |An entry of one stretch needs no notes: its line is used as it is. For an entry of several stretches write its
       |notes from their lines: one paragraph of at most 55 words, in plain past tense, saying what that work
       |accomplished, without repetition and with nothing the lines do not say.
       |
       |Answer at once, without deliberating, in exactly this format, every day in turn with its entries under it:
       |${dayMarker("<the day>")}
       |${entryMarker(Vector(1, 2))}
       |<the notes of the entry made of stretches 1 and 2>
       |${entryMarker(Vector(3))}
       |
       |THE DAYS:
       |${days.map((day, stretches) => s"Day $day:\n${numbered(stretches)}").mkString("\n\n")}""".stripMargin

  /** The answer's entries, by day, each with the numbers of its stretches and its notes, which for one stretch are its
    * line; `days` are the days asked about, with their lines. Every stretch of a day must be in exactly one of its
    * entries, and no notes may be missing: an answer that breaks that is refused. Notes may be longer than
    * [[EntryNotesMax]].
    */
  def parseDayEntries(
    answer: String,
    days: Vector[(String, Vector[String])]): Either[String, Map[String, Vector[(Vector[Int], String)]]] =
    val starts = days.map((day, _) => day -> answer.indexOf(dayMarker(day)))
    val Entry  = """===ENTRY ([0-9][0-9, ]*)===""".r
    starts.collectFirst { case (day, -1) => day } match
      case Some(day) => Left(s"the answer lacks entries for $day")
      case None      =>
        days.foldLeft(Right(Map.empty): Either[String, Map[String, Vector[(Vector[Int], String)]]]) { case (acc, (day, lines)) =>
          acc.flatMap { done =>
            val start   = answer.indexOf(dayMarker(day))
            val end     = starts.map(_._2).filter(_ > start).minOption.getOrElse(answer.length)
            val section = answer.substring(start + dayMarker(day).length, end)
            val marks   = Entry.findAllMatchIn(section).toVector
            val entries = marks.zipWithIndex.map { (m, i) =>
              val stop = if i + 1 < marks.length then marks(i + 1).start else section.length
              (
                m.group(1).split(",").map(_.trim).filter(_.nonEmpty).map(_.toInt).toVector,
                section.substring(m.end, stop).replaceAll("\\s+", " ").trim
              )
            }
            if entries.flatMap(_._1).sorted != lines.indices.map(_ + 1).toVector then
              Left(s"the entries for $day do not put each of its ${lines.size} stretches in exactly one entry")
            else
              val noted = entries.map {
                case (Vector(only), _)  => Vector(only) -> lines(only - 1)
                case (several, notes)   => several      -> notes
              }
              if noted.exists(_._2.isEmpty) then Left(s"an entry for $day has no notes")
              else Right(done + (day -> noted))
          }
        }

  /** The prompt for shorter wordings of notes that came out too long; its answer is read by [[parseStretchLines]]. */
  def shorterNotes(notes: Vector[String]): String =
    s"""Each text below is the notes of a time entry on a client's invoice, and is too long. Write each again in at most 45
       |words, as one paragraph in plain past tense that still names every different thing done, dropping detail about
       |each instead.
       |
       |Answer at once, without deliberating, in exactly this format, with every number in turn:
       |===LINE 1===
       |<the shorter text 1>
       |
       |THE TEXTS:
       |${notes.zipWithIndex.map((n, i) => s"${i + 1}. $n").mkString("\n")}""".stripMargin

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
