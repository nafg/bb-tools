package billing

import billingcore.*

/** The billing state as text, for agents and the terminal. */
object Text:
  private def hm(ms: Long): String = Durations.hoursMinutes(ms)

  def clock(cal: Calendar)(ms: Long): String =
    val secs = (ms - cal.dayStart(ms)) / 1000
    f"${secs / 3600}%02d:${(secs % 3600) / 60}%02d"

  def stamp(cal: Calendar)(ms: Long): String = s"${cal.dayOf(ms)} ${clock(cal)(ms)}"

  /** Threads with unbilled client time, archived ones first: the list to act on. */
  def pending(o: Overview): String =
    val rows = o.threads.filter(_.standing.needsDecision).sortBy(-_.totals.unbilledMs)
    val range = if o.since == 0 then "all recorded time" else s"threads with time recorded since ${o.calendar.dayOf(o.since)}"
    if rows.isEmpty then s"No archived client thread has unbilled time ($range)."
    else
      (s"Archived client threads with unbilled time ($range):" +: rows.map { t =>
        s"- ${t.title} [${t.threadId}] (${t.projectName}): ${Words.totals(t.totals, t.submissions)}, ${Words.when(t, o.calendar.dayOf)}; ${Words.billsTo(t.resolved)}"
      }).mkString("\n")

  /** Every thread with recorded time since the overview's start, as a tree by bb project. */
  def threads(o: Overview): String =
    val all                                                = o.threads
    val ids                                                = all.map(_.threadId).toSet
    val children                                           = all.groupBy(_.parentThreadId.filter(ids).getOrElse(""))
    def line(t: ThreadAccount, depth: Int): Vector[String] =
      s"${"  " * depth}- ${t.title} [${t.threadId}]: ${Words.billsTo(t.resolved)} (${Words.decidedBy(t.resolved, t.threadId)}); ${Words
          .totals(t.totals, t.submissions)}; ${t.standing.label}; ${Words.when(t, o.calendar.dayOf)}" +:
        children.getOrElse(t.threadId, Vector.empty).sortBy(_.title).flatMap(c => line(c, depth + 1))
    val roots                                              = all.filter(t => t.parentThreadId.filter(ids).isEmpty)
    val header = "Threads with recorded attention" + (if o.since == 0 then "" else s" since ${stamp(o.calendar)(o.since)}") + s" (${o.calendar.timeZone})"
    header +: roots
      .groupBy(t => (t.projectId, t.projectName))
      .toVector
      .sortBy(_._1._2)
      .flatMap { case ((projectId, name), rs) =>
        val zoho = o.projectRules.get(projectId) match
          case Some(ProjectRule.Default(z))    => s"default ${z.projectName} / ${z.taskName}"
          case Some(ProjectRule.NotClientWork) => "not client work"
          case None                            => "no single Zoho project, not marked not client work"
        s"## ${if name.isEmpty then "(unknown bb project)" else name} ($zoho)" +: rs.sortBy(_.title).flatMap(r =>
          line(r, 0)
        )
      } mkString "\n"

  /** A submission plan in full: windows with keys, stretches to settle with keys, dated entries, hand-entered time. */
  def plan(p: PlanResult): String =
    val cal                                                 = p.calendar
    def title(t: String)                                    = p.titles.getOrElse(t, t)
    val windows                                             = p.lines.map { l =>
      val w     = l.window
      val bills = if l.stretch.ownMs == w.durationMs then hm(w.durationMs) else s"${hm(l.stretch.ownMs)} of ${hm(w.durationMs)} to bill"
      s"- ${w.day} ${clock(cal)(w.start)}–${clock(cal)(w.end)} ($bills) ${title(w.threadId)}: ${l.summary}${if l.fromModel then ""
        else " (first message; no summary yet)"}\n  key: ${w.key}"
    }
    def shared(b: SharedBlock)                              =
      val who = b.threadIds.toSeq.sorted.map(t => s"${title(t)} [$t]").mkString(" + ")
      val has = b.shares.toVector.sortBy(_._1).map((t, ms) => s"${title(t)} ${hm(ms)}") ++
        Option.when(b.nobodyMs > 0)(s"nobody ${hm(b.nobodyMs)}") ++ Option.when(b.undecidedMs > 0 && b.undecidedMs < b.durationMs)(s"undecided ${hm(b.undecidedMs)}")
      s"- ${b.block.day} ${clock(cal)(b.start)}–${clock(cal)(b.end)} (${hm(b.durationMs)}): $who\n  key: ${b.key.text}" +
        (if has.isEmpty then "" else s"\n  ${has.mkString(", ")}")
    val entries                                             = p.entries.map(e =>
      s"- ${e.day}: ${hm(e.exactMs)} recorded, ${ZohoEntries.logTime(e.billedMinutes)} to Zoho${
          if e.lessMinutes > 0 then s" (${Words.lessMinutes(e.lessMinutes)})" else ""
        }${
          if e.notesEdited then " (notes edited)"
          else if e.notesFromModel then " (notes by the model)"
          else " (notes are the lines joined; --summaries writes them)"
        }\n  notes: ${e.notes.replace("\n", " / ")}"
    )
    val hand                                                = p.handEntered.map(h =>
      s"- ${h.entry.date}: ${hm(h.entry.minutes * 60_000)} ${h.entry.taskName} by ${h.entry.userName}: ${h.entry.notes} (${h.entry.billedStatus})"
    )
    Vector(
      s"# ${p.root.title} [${p.root.threadId}]",
      p.target.fold("Not client work: choose where it bills first.")(z => s"Bills to ${Words.target(z)}"),
      p.covered.map(c => s"${c.title} [${c.threadId}]: ${Words.totals(c.totals, c.submissions)}").mkString("\n"),
      if p.leftOut.nonEmpty then
        s"Left out: ${p.leftOut.map((t, why) => s"${t.title} [${t.threadId}] ($why)").mkString("; ")}"
      else "",
      if p.history.isEmpty then "Nothing of these threads was sent or settled before."
      else
        "Sent or settled before:\n" + p.history.map(sub =>
          s"- ${Words.submission(sub, stamp(cal))} [${sub.id}]"
        ).mkString("\n")
      ,
      if p.later.nonEmpty then
        s"Not in this draft: ${p.later.size} stretch(es), ${hm(p.later.map(_.stretch.keptMs).sum)}, stay unbilled."
      else "",
      if p.blockers.nonEmpty then s"Blocked: ${p.blockers.mkString("; ")}" else "Ready to send.",
      if !p.summariesAvailable then
        "The thread-summaries plugin is unavailable: a stretch without a line shows your first message in it."
      else "",
      "",
      s"## Windows (${p.lines.size}; ${hm(p.plan.totalMs)} to bill)",
      if windows.isEmpty then "(none)" else windows.mkString("\n"),
      "",
      s"## Shared stretches to settle (${p.plan.undecided.size})",
      if p.plan.undecided.isEmpty then "(none)" else p.plan.undecided.map(shared).mkString("\n"),
      if p.plan.decided.nonEmpty then
        s"\n## Settled (${p.plan.decided.size})\n${p.plan.decided.map(shared).mkString("\n")}"
      else "",
      "",
      "## Zoho entries this would create",
      if entries.isEmpty then "(none)" else entries.mkString("\n"),
      if hand.nonEmpty then
        s"\n## Already in Zoho on these dates, not from bb (check for double billing)\n${hand.mkString("\n")}"
      else "",
      p.handEnteredError.fold("")(e => s"\nCould not read Zoho's existing entries: $e")
    ).filter(_.nonEmpty).mkString("\n")

  /** Everything worked and not paid for: per client, what is the user's to do and what is on its way. */
  def outstanding(o: Outstanding): String =
    def money(w: Worth)                                = Words.worth(w, Words.wholeDollars)
    def places(ps: Iterable[ZohoPlace])                = ps.map(_.project).toVector.distinct.sorted.mkString(", ")
    def range(days: Iterable[String])                  = if days.min == days.max then days.min else s"${days.min} to ${days.max}"
    def entries(es: Outstanding.Entries)               =
      s"${money(es.worth)}, ${places(es.all.map(_.place))}, worked ${range(es.all.map(_.day))}"
    def invoices(is: Vector[OpenInvoice])              =
      is.map(i => s"  - ${i.number}, ${Words.dollars(i.balanceCents)}: ${Words.invoice(i, o.today)}")
    def section(title: String, lines: Seq[String])     = (s"## $title" +: lines).mkString("\n")
    val unread   = o.zoho.left.toOption.map(e => s"Zoho could not be read, so what is in Zoho or invoiced is not shown, and hours have no dollars: $e")
    val totals   =
      s"To send: ${money(o.toSend)}. In Zoho for you to invoice: ${money(o.toInvoice)}. Invoiced, waiting to be paid: ${Words.dollars(o.unpaidCents)}."
    val unchosen = Option.when(o.unchosen.nonEmpty)(section(
      s"No client chosen: ${Durations.short(o.unchosenMs)}",
      o.unchosen.map { t =>
        val under = if t.under == 0 then "" else s", with ${t.under} under it"
        s"- ${t.account.title} [${t.account.threadId}] (${t.account.projectName})$under: ${Durations.short(t.ms)}, since ${t.since.day}"
      }
    ))
    val clients  = o.clients.map { c =>
      val yours = Vector(
        Option.when(c.toDecide.nonEmpty)(s"- decide who gets ${Durations.short(c.toDecide.values.sum)} shared with other threads"),
        Option.when(c.waitingMs > 0)(s"- ${Durations.short(c.waitingMs)} can be sent once the time shared around it is decided"),
        Option.when(c.ready.ms > 0) {
          val ready = c.unsent.filter(_._2.ready.nonEmpty)
          s"- send ${money(c.ready)}, ${places(ready.map(_._1))}, worked ${range(ready.flatMap(_._2.ready.map(_.day)))}" +
            c.readyInvoicedOn.flatMap(Words.sendBy(_, o.today)).fold("")(by => s". $by")
        },
        Option.when(c.toInvoice.all.nonEmpty)(
          s"- invoice ${entries(c.toInvoice)}${c.lastInvoiced.fold("")(d => s"; last invoiced $d")}"
        )
      ).flatten ++ Option.when(c.drafts.nonEmpty)(("- send these draft invoices" +: invoices(c.drafts)).mkString("\n"))
      val onIts = c.automatic.map((day, es) => s"- ${entries(es)}: ${Words.invoicedOn(day, o.today)}") ++
        Option.when(c.unpaid.nonEmpty)(
          (s"- unpaid: ${Words.dollars(c.unpaidCents)}, ${Words.unpaid(c.unpaid, o.today)}" +: invoices(c.unpaid)).mkString("\n")
        )
      section(
        c.client.name,
        Option.when(yours.nonEmpty)("Yours to do:").toVector ++ yours ++ Option.when(onIts.nonEmpty)("On its way:") ++ onIts
      )
    }
    val old      = Option.when(o.old.entries.nonEmpty || o.old.invoices.nonEmpty)(section(
      "Over a year old, in none of the above",
      o.old.entries.groupBy(_.place.client).toVector.sortBy(_._1.name).map((c, es) =>
        s"- ${c.name}: in Zoho, not invoiced: ${entries(Outstanding.Entries(es))}"
      ) ++ o.old.invoices.groupBy(_.client).toVector.sortBy(_._1.name).map((c, is) => (s"- ${c.name}: invoices" +: invoices(is)).mkString("\n"))
    ))
    (Vector(s"# Worked and not paid for, ${o.today}") ++ unread ++ Vector(totals) ++ unchosen ++ clients ++ old).mkString("\n\n")

  def trace(t: ZohoTrace, cal: Calendar): String =
    t match
      case ZohoTrace.TimerRan(s, e, d)      =>
        val end = if cal.dayOf(e) == cal.dayOf(s) then clock(cal)(e) else stamp(cal)(e)
        s"Zoho timer ran ${stamp(cal)(s)} to $end (${hm(e - s)}): $d"
      case ZohoTrace.TimerLeftRunning(s, d) =>
        s"Zoho timer started ${stamp(cal)(s)}, not stopped in this thread (stopped elsewhere; see Zoho for its length): $d"

  def audit(a: Service#Audit): String =
    val cal     = a.calendar
    val sent    =
      a.submission.entries.map(e =>
        s"- ${e.day}: ${hm(e.minutes * 60_000)}${e.timeEntryId.fold("")(id => s" (entry $id)")}: ${e.notes.take(120)}"
      )
    val found   = a.insideSentRange.map((t, tr) => s"- ${a.titles.getOrElse(t, t)} [$t]: ${trace(tr, cal)}")
    val pre     = a.preExisting.map(e =>
      s"- ${e.date}: ${hm(e.minutes * 60_000)} ${e.taskName} by ${e.userName}: ${e.notes.take(120)} (${e.billedStatus})"
    )
    val verdict =
      if a.insideSentRange.nonEmpty && a.preExisting.nonEmpty then
        "Likely double billed: the threads ran the Zoho timer inside the sent range, and Zoho has entries on those days that bb did not create. Compare the spans above with the pre-existing entries; undo the submission or strike those stretches and resend."
      else if a.insideSentRange.nonEmpty then
        "The threads ran the Zoho timer inside the sent range, but Zoho shows no other entry on those days for this project: the timer's time may have gone to another project, or was discarded."
      else if a.preExisting.nonEmpty then
        "No Zoho timer call inside the sent range, but Zoho has entries on those days that bb did not create: check them against the sent stretches by hand."
      else "No sign of double billing: no Zoho timer call inside the sent range, and no other Zoho entry on those days."
    Vector(
      s"# Audit of ${a.submission.id}: ${Words.submission(a.submission, stamp(cal))}",
      "",
      "## Sent",
      if sent.isEmpty then "(nothing: marked settled)" else sent.mkString("\n"),
      "",
      "## Zoho timer calls found inside the sent range",
      if found.isEmpty then "(none)" else found.mkString("\n"),
      "",
      "## Zoho entries on those days not made by bb",
      if pre.isEmpty then "(none)" else pre.mkString("\n"),
      a.preExistingError.fold("")(e => s"Could not read Zoho: $e"),
      "",
      verdict
    ).filter(_ != null).mkString("\n")

  def submission(s: SubmissionRecord, cal: Calendar): String =
    s"- ${Words.submission(s, stamp(cal))} [${s.id}]" +
      s.entries.flatMap(_.timeEntryId).map(id => s" (entry $id)").mkString
