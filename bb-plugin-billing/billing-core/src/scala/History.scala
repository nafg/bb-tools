package billingcore

/** What was sent to Zoho or settled before, on the days from `from` to `to`, either of which may be open: the submissions
  * with work on those days, the latest made first. `report` is what was sent of it, per thread, as Markdown.
  */
final case class History private (timeZone: String, submissions: Vector[SubmissionRecord], sentMinutes: Long, report: String):
  def encode: Wire.Obj =
    Wire.obj(
      "timeZone"    -> Wire.Str(timeZone),
      "submissions" -> Wire.Arr(submissions.map(_.encode)),
      "sentMinutes" -> Wire.Num(sentMinutes.toDouble),
      "report"      -> Wire.Str(report)
    )

object History:
  /** `all` are the submissions of the one the report is about, called `name` in it. */
  def of(name: String, all: Vector[SubmissionRecord], from: Option[CivilDate], to: Option[CivilDate], calendar: Calendar, timeZone: String): History =
    def asked(day: String) = from.forall(_.iso <= day) && to.forall(day <= _.iso)
    // One that settled time without billing it has no entries, and neither has one whose answer from Zoho was lost.
    def days(s: SubmissionRecord) =
      if s.entries.nonEmpty then s.entries.map(_.day) else s.spans.flatMap(sp => Vector(sp.start, sp.end - 1)).map(calendar.dayOf)
    val within = all.filter(s => days(s).exists(asked) || (from.isEmpty && to.isEmpty)).sortBy(-_.createdAt)
    val sent   = within.flatMap(s => s.sentTo.toVector.flatMap(t => s.entries.filter(e => asked(e.day)).map((s, t, _))))
    val lines  = sent.groupBy((s, t, _) => (s.rootThreadId, t.projectId, t.taskId)).values.toVector.map { group =>
      val (s, t, _) = group.head
      val on        = group.map(_._3.day).distinct.sorted
      (on.head, s.rootTitle) -> s"- ${s.rootTitle} (${t.projectName} / ${t.taskName}): ${Durations.hoursMinutes(group.map(_._3.minutes).sum * 60_000)} on ${on.mkString(", ")}"
    }.sortBy(_._1).map(_._2)
    val minutes = sent.map(_._3.minutes).sum
    val first   = from.map(_.iso).orElse(sent.map(_._3.day).minOption)
    val last    = to.map(_.iso).orElse(sent.map(_._3.day).maxOption)
    val range   = first.zip(last).fold("")((a, b) => s": $a to $b")
    History(timeZone, within, minutes, (s"# $name$range\n\nTotal: ${Durations.hoursMinutes(minutes * 60_000)}\n" +: lines).mkString("\n"))

  def decode(value: Wire): Option[History] =
    for
      zone    <- value.field("timeZone").flatMap(_.asStr)
      subs    <- value.field("submissions").flatMap(_.asArr).map(_.map(SubmissionRecord.decode))
      if subs.forall(_.nonEmpty)
      minutes <- value.field("sentMinutes").flatMap(_.asNum)
      report  <- value.field("report").flatMap(_.asStr)
    yield History(zone, subs.flatten, minutes.toLong, report)
