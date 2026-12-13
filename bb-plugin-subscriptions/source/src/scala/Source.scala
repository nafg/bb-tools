package subscriptionsource

import upickle.default.*

/** A subject a thread wants to subscribe to, written as subjects of `kind` are: `kind` is the name of the event type
  * that is a kind of subject (see [[EventType.subject]]).
  */
final case class ResolveRequest(kind: String, subject: String) derives ReadWriter

/** What a source made of a subject written for one of its kinds. Written as JSON `{"subject": …, "label": …}` or
  * `{"invalid": reason}`.
  */
enum Resolution:
  /** `subject` is its canonical form, stored and handed to every check; `label` is how messages name it. */
  case Resolved(subject: String, label: String)
  case Invalid(reason: String)

object Resolution:
  given ReadWriter[Resolution] = readwriter[ujson.Value].bimap(
    {
      case Resolved(subject, label) => ujson.Obj("subject" -> subject, "label" -> label)
      case Invalid(reason)          => ujson.Obj("invalid" -> reason)
    },
    json =>
      json.obj.get("invalid") match
        case Some(reason) => Invalid(reason.str)
        case None         => Resolved(json("subject").str, json("label").str)
  )

/** One check of a subscribed subject of `kind`, as the source resolved it. `types` are the event types the subscriber
  * wants; a source may leave unread what none of them needs. `previous` is the state the last check returned, or
  * `None` when the thread is subscribing; a first check reports nothing, it only records where things stand. `force`
  * asks the source to also read what it normally reads only when something has changed.
  */
final case class CheckRequest(kind: String, subject: String, types: List[String], previous: Option[String], force: Boolean)
    derives ReadWriter

/** The result of a check.
  *
  * `state` is opaque to the broker: stored and passed back as the next check's `previous`. `events` are what happened
  * since then, in order, none on a first check; the broker delivers those the subscription selects. `summary`
  * describes where the subject stands now. `finished` means nothing more will happen to it, which ends the
  * subscription. `link` is how a message points at the subject.
  */
final case class CheckResult(
    state: String,
    label: String,
    summary: String,
    link: String,
    events: List[Event],
    finished: Boolean
) derives ReadWriter

/** The RPC method names a source plugin registers, discoverable, for the subscriptions plugin to find and call. */
object SourceMethods:
  /** Takes nothing; answers `{"eventTypes": [EventType, …]}`, the roots of the source's types. */
  val EventTypes = "subscriptionsEventTypes"
  /** Takes a [[ResolveRequest]]; answers a [[Resolution]]. */
  val Resolve = "subscriptionsResolve"
  /** Takes a [[CheckRequest]]; answers a [[CheckResult]], or fails with a message saying why the check failed. */
  val Check = "subscriptionsCheck"

/** Text helpers for quoting what people wrote. */
object Text:
  private val MaxChars = 1500

  /** The text as GitHub or GitLab displays it: without HTML comments, which bots use for hidden markers, and without
    * runs of blank lines.
    */
  def visibleText(body: String): String =
    body
      .replaceAll("(?s)<!--.*?-->", "")
      // Formatting tags carry no information for an agent; their text stays. Tags that break a line or paragraph
      // become a space so the words on either side stay apart.
      .replaceAll("(?i)</?(p|br|div)\\b[^>]*>", " ")
      .replaceAll("(?i)</?(strong|b|em|i|small|sub|sup|code|span)\\b[^>]*>", "")
      .linesIterator
      .map(compactLine)
      .mkString("\n")
      .replaceAll("\n{3,}", "\n\n")
      .trim

  /** Drops the padding a Markdown table or aligned text carries: runs of spaces inside the line, and the dashes of
    * a table's separator row beyond three. Leading indentation is kept, since it can be meaningful.
    */
  private def compactLine(line: String): String =
    val indent = line.takeWhile(_ == ' ')
    val rest   = line.drop(indent.length).stripTrailing.replaceAll(" {2,}", " ")
    val table  = if rest.matches("""\|?(\s*:?-+:?\s*\|)+\s*:?-*:?\s*""") then rest.replaceAll("-{4,}", "---") else rest
    indent + table

  /** The visible text, cut to a length fit for a message. */
  def excerpt(body: String): String =
    val trimmed = visibleText(body)
    if trimmed.length <= MaxChars then trimmed else trimmed.take(MaxChars) + "… (cut; open the link for the rest)"

  /** `text` indented as a quote under a list item or heading. */
  def quoted(text: String): String = text.linesIterator.map("  " + _).mkString("\n")
