package subscriptionscore

import subscriptionsource.*

/** What a subscriber is told after a check. */
object Report:
  /** Events listed under one heading, at most; the rest are counted and left to the link. */
  private val MaxItems = 10

  def prefix(subscription: Int): String = s"[bb subscription #$subscription]"

  /** The events `subscriber` is told about: those `selection` delivers, less those it caused itself. */
  def delivered(selection: Selection, subscriber: String, events: List[Event]): List[Event] =
    events.filter(e => selection.delivers(e) && !e.byThread.contains(subscriber))

  /** The lines telling about `events`, in order. Events that share a heading are listed under it where the first of
    * them is; past [[MaxItems]] of them, the list says how many more there are at `link`.
    */
  def lines(events: List[Event], link: String): List[String] =
    events.zipWithIndex.flatMap { (event, i) =>
      event.heading match
        case None                                                                => List(event.text)
        case Some(heading) if events.take(i).exists(_.heading.contains(heading)) => Nil
        case Some(heading) =>
          val items = events.filter(_.heading.contains(heading)).map(_.text)
          val more  = if items.size > MaxItems then List(s"…and ${items.size - MaxItems} more on $link") else Nil
          heading :: items.take(MaxItems) ++ more
    }

  /** The message for subscription `id` after a check that returned `result`, or None when there is nothing to say.
    * `recovered` means the checks before it failed. The subscriber's `prompt` comes with the events it is told about,
    * not with news about checking or the subscription ending alone.
    */
  def message(id: Int, recovered: Boolean, result: CheckResult, delivered: List[Event], prompt: Option[String]): Option[String] =
    val all =
      (if recovered then List(s"Checking ${result.label} works again.") else Nil) ++
        lines(delivered, result.link) ++
        (if result.finished then List(s"This subscription has ended: ${result.label} is now ${result.summary}.") else Nil)
    val withPrompt = prompt.filter(_ => delivered.nonEmpty).fold("")("\n\n" + _)
    Option.when(all.nonEmpty)(s"${prefix(id)} ${all.mkString("\n")}\n${result.link}$withPrompt")
