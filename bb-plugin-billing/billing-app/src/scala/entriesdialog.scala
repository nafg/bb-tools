package billingapp

import billingcore.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*

import org.scalajs.dom

import scala.scalajs.js

/** The ticked stretches as the Zoho entries they will be sent as: one per piece of work, with its time and notes. It
  * asks for them when it opens, and sends exactly what it shows when confirmed.
  */
object EntriesDialog:
  /** The ticked stretches of one billing root. */
  final case class Part(root: String, title: String, stretches: Vector[StretchId])

  final case class Props(
    call: RpcCall,
    parts: Vector[Part],
    timeZone: String,
    /** Told of what was sent each time some is: the submissions made since the dialog opened, and all their stretches. */
    sent: (Vector[SubmissionRecord], Set[StretchId]) => Callback,
    close: Callback)

  /** One entry: the draft it was priced as, what confirming it agrees to, and its notes as edited here. `sent` is its
    * place among those sent from here, once it is.
    */
  final case class Entry(
    plan: PlanJs,
    confirmed: Confirmed,
    time: EntryToSend,
    notes: String,
    sent: Option[Int]):
    def edited: Boolean                = sent.isEmpty && notes != time.notes
    def stretches: Vector[StretchId]   = plan.windows.toVector.map(l => StretchId(l.threadId, l.start.toLong))

  /** Where the entries of one part stand. */
  enum Stage:
    case Preparing
    case Failed(why: String)
    case Ready(entries: Vector[Entry])

  final case class State(
    /** By billing root. */
    stages: Map[String, Stage],
    sending: Boolean,
    failure: Option[String],
    made: Vector[SubmissionRecord] = Vector.empty):
    def entries(root: String): Vector[Entry] =
      stages.get(root) match
        case Some(Stage.Ready(entries)) => entries
        case _                          => Vector.empty

  /** What sending did, in a line: the submissions it made, of these stretches. */
  def outcome(made: Vector[SubmissionRecord], stretches: Set[StretchId]): String =
    val entries = made.flatMap(_.entries).filter(_.timeEntryId.isDefined)
    if entries.isEmpty then s"Marked ${counted(stretches.size, "stretch")} as done; there was nothing new to bill."
    else
      s"Sent ${counted(entries.length, "Zoho entry")}, ${hoursMinutes(entries.map(_.minutes).sum * 60_000.0)}. The client's row in the Clients tab can undo ${if made.length == 1 then "it" else "each"}."

  final class Backend($ : BackendScope[Props, State]):
    private val onKey: js.Function1[dom.KeyboardEvent, Unit] = e => if e.key == "Escape" then close.runNow()

    def start: Callback =
      Callback(dom.window.addEventListener("keydown", onKey)) >> $.props.flatMap(p => Callback.traverse(p.parts)(prepare))

    def stop: Callback = Callback(dom.window.removeEventListener("keydown", onKey))

    /** Does `next`, after asking when it would lose notes the user changed. */
    private def losingNotes(next: Callback): Callback =
      $.props.zip($.state).flatMap { (p, s) =>
        val edited = p.parts.flatMap(part => s.entries(part.root)).count(_.edited)
        next.when_(edited == 0 || dom.window.confirm(
          s"You changed the notes of ${if edited == 1 then "an entry" else s"$edited entries"} not sent yet. Discard what you wrote?"
        ))
      }

    /** Closes it, unless entries are on their way to Zoho. */
    private def close: Callback = $.state.flatMap(s => losingNotes($.props.flatMap(_.close)).unless_(s.sending))

    private def stage(root: String, to: Stage): Callback =
      $.modState(s => s.copy(stages = s.stages.updated(root, to)))

    /** Asks for the entries of `stretches`, which take the place of those of `part` not sent yet. */
    private def prepare(part: Part, stretches: Vector[StretchId], sent: Vector[Entry]): Callback =
      $.props.flatMap(p =>
        $.modState(s => s.copy(stages = s.stages.updated(part.root, Stage.Preparing), failure = None)) >>
          Callback.future(
            rpc(p.call, BillingRpc.PrepareEntries(part.root, subthreads = true, DraftPick.These(stretches.toSet)))
              .map { r =>
                val entries  = r.plans.toVector.flatMap { plan =>
                  Option(plan.toSend).toVector.map(required(_, Confirmed.decode))
                    .flatMap(c => c.entries.map(e => Entry(plan, c, e, e.notes, sent = None)))
                }
                val blockers = r.plans.toVector.flatMap(_.blockers.toVector).distinct
                stage(
                  part.root,
                  if blockers.nonEmpty then Stage.Failed(blockers.mkString("; "))
                  else if entries.isEmpty && sent.isEmpty then Stage.Failed("None of this time is left to bill.")
                  else Stage.Ready(sent ++ entries)
                )
              }
              .recover { case e => stage(part.root, Stage.Failed(errorMessage(e))) }
          )
      )

    private def prepare(part: Part): Callback = prepare(part, part.stretches, Vector.empty)

    /** Asks again for the entries not sent yet, when what they would send is no longer what was prepared. */
    private def prepareAgain: Callback =
      losingNotes($.props.zip($.state).flatMap((p, s) =>
        Callback.traverse(p.parts) { part =>
          val (sent, left) = s.entries(part.root).partition(_.sent.nonEmpty)
          prepare(part, left.flatMap(_.stretches), sent).when_(left.nonEmpty)
        }
      ))

    /** The minutes each entry bills, by billing root: priced in the order they go out, after those already sent from
      * here. Threads that bill to one Zoho project share its rounding, so none is priced alone.
      */
    private def minutesOf(p: Props, s: State): Map[String, Vector[Long]] =
      val all    = p.parts.flatMap(part => s.entries(part.root).zipWithIndex.map((e, i) => (part.root, i, e)))
        .sortBy(_._3.sent.getOrElse(Int.MaxValue))
      val billed = ZohoEntries.billedInTurn(
        all.map { (_, _, e) =>
          val priced = e.plan.entries.find(_.day == e.time.day).get
          ZohoEntries.Outgoing(
            (e.confirmed.target.projectId, e.confirmed.target.taskId, e.time.day),
            e.time.exactMs,
            SentThatDay(priced.sentBefore.exactMs.toLong, priced.sentBefore.minutes.toLong)
          )
        },
        all.headOption.fold(1)(_._3.plan.entries(0).incrementMinutes)
      )
      all.zip(billed).groupMap(_._1._1)((of, minutes) => of._2 -> minutes).map((root, of) => root -> of.sortBy(_._1).map(_._2))

    /** Sends each part's entries in turn, stopping at the first that cannot be sent. Closes once all of them are out; what
      * is not, stays as it was.
      */
    private def send: Callback =
      $.props.zip($.state).flatMap { (p, s) =>
        val minutes = minutesOf(p, s)
        val unsent  = p.parts.map(part => part.root -> s.entries(part.root).zip(minutes.getOrElse(part.root, Vector.empty)).filter(_._1.sent.isEmpty))
          .filter(_._2.nonEmpty)
        def next(left: Vector[(String, Vector[(Entry, Long)])]): Callback =
          left match
            case (root, entries) +: rest =>
              val confirmed = Confirmed(
                entries.head._1.confirmed.target,
                entries.flatMap(_._1.confirmed.seenInZoho).toSet,
                entries.map((e, billed) => e.time.copy(billedMinutes = billed, notes = e.notes.trim))
              )
              Callback.future(
                rpc(p.call, BillingRpc.SubmitEntries(root, confirmed))
                  .map(r => wentOut(p, root, records(r.submissions), nullable(r.failure).fold(next(rest))(stopped)))
                  .recover { case e => stopped(errorMessage(e)) }
              )
            case _                       =>
              $.modState(
                _.copy(sending = false),
                $.state.flatMap { st =>
                  val done = p.parts.forall(part => st.stages.get(part.root).exists {
                    case Stage.Ready(entries) => entries.forall(_.sent.nonEmpty)
                    case _                    => false
                  })
                  p.close.when_(done)
                }
              )
        def stopped(why: String): Callback = $.modState(_.copy(sending = false, failure = Some(why)))
        $.modState(_.copy(sending = true, failure = None)) >> next(unsent)
      }

    /** The first entries of `root` not sent yet went out, one for each of `submissions`. */
    private def wentOut(p: Props, root: String, submissions: Vector[SubmissionRecord], next: Callback): Callback =
      $.modState(
        s =>
          val (sent, left) = s.entries(root).partition(_.sent.nonEmpty)
          val (now, still) = left.splitAt(submissions.length)
          s.copy(
            made = s.made ++ submissions,
            stages = s.stages.updated(root, Stage.Ready(sent ++ now.zipWithIndex.map((e, i) => e.copy(sent = Some(s.made.length + i))) ++ still))
          ),
        $.state.flatMap { s =>
          val stretches = p.parts.flatMap(part => s.entries(part.root)).filter(_.sent.nonEmpty).flatMap(_.stretches).toSet
          p.sent(s.made, stretches).when_(submissions.nonEmpty)
        } >> next
      )

    private def edit(root: String, i: Int, notes: String): Callback =
      $.modState(s =>
        s.copy(stages = s.stages.updated(root, Stage.Ready(s.entries(root).zipWithIndex.map((e, j) => if j == i then e.copy(notes = notes) else e))))
      )

    private def tooLong(notes: String): Boolean = notes.trim.length > ZohoEntries.NotesMaxLength

    private def entry(p: Props, s: State, part: Part, e: Entry, i: Int, minutes: Long): VdomNode =
      val text     = e.notes
      val windows  = e.plan.windows.toVector.sortBy(_.start)
      val nothing  = minutes == 0
      val recorded = Durations.toTheSecond(e.time.exactMs)
      <.div(
        ^.key       := s"${part.root}-$i",
        ^.className := "space-y-1 rounded border border-border p-2",
        <.div(
          ^.className := "flex flex-wrap items-baseline gap-x-2",
          <.span(^.className := "font-medium", Words.dayLabel(e.time.day)),
          <.span(^.className := "text-sm font-semibold tabular-nums", if nothing then "Nothing new to bill" else hoursMinutes(minutes * 60_000)),
          <.span(
            ^.className := "text-muted-foreground",
            whereItWent(windows.flatMap(_.others).map((t, ms) => t -> ms.toLong), windows.map(_.nobodyMs.toLong).sum, t => e.plan.titles.getOrElse(t, t))
              .fold(s"$recorded recorded")(went => s"$recorded of this thread's own time; the rest: $went")
          ),
          <.span(
            ^.className := "text-muted-foreground",
            windows.map(w => clock(w.start, p.timeZone)).mkString("from ", ", ", "")
          )
        ),
        if e.sent.nonEmpty then <.div(<.span(^.className := "font-medium text-green-700", "Sent. "), text)
        else if nothing && !tooLong(text) then
          <.div(
            "A day's time is rounded up to a whole minute once, and what is billed before this for the day covers it. Nothing goes to Zoho for it, so the client will not see:",
            <.div(^.className := "text-muted-foreground", text)
          )
        else <.textarea(
          ^.className := "w-full rounded-md border border-input bg-background px-2 py-1 outline-none focus-visible:ring-2 focus-visible:ring-ring",
          ^.rows      := 3,
          ^.disabled  := s.sending,
          ^.value     := text,
          ^.onChange ==> ((ev: ReactEventFromInput) =>
            val v = ev.target.value
            edit(part.root, i, v)
          )
        ),
        <.div(
          ^.className := "text-destructive",
          s"${text.trim.length} characters: Zoho takes at most ${ZohoEntries.NotesMaxLength}. Shorten this to send it."
        ).when(e.sent.isEmpty && tooLong(text))
      )

    private def partView(p: Props, s: State, part: Part, minutes: Vector[Long]): VdomNode =
      <.div(
        ^.key       := part.root,
        ^.className := "space-y-2",
        <.div(^.className := "text-sm font-medium", part.title),
        s.stages.getOrElse(part.root, Stage.Preparing) match
          case Stage.Preparing           =>
            <.div(
              ^.className := "text-muted-foreground",
              s"Grouping ${part.stretches.length} ${if part.stretches.length == 1 then "stretch" else "stretches"} into entries… ",
              RunningTime.Component()
            )
          case Stage.Failed(why)         =>
            <.div(
              ^.className := "space-y-1",
              banner("error", why),
              <.button(^.`type` := "button", ^.className := buttonClass, ^.disabled := s.sending, ^.onClick --> prepare(part), "Try again")
            )
          case Stage.Ready(entries) =>
            val plans  = entries.map(_.plan)
            val target = entries.headOption.map(_.confirmed.target)
            val byHand = plans.flatMap(_.handEntered.toVector).distinctBy(_.timeEntryId)
            React.Fragment(
              <.div(
                ^.className := "text-muted-foreground",
                target.map(t => s"To ${t.customerName}: ${t.projectName} / ${t.taskName}")
              ),
              Option.when(byHand.nonEmpty)(<.div(
                ^.className := "space-y-0.5 rounded border border-amber-500/40 bg-amber-500/10 px-2 py-1",
                <.div(^.className := "font-medium", "Already in Zoho on these dates, not from bb: check that this is not the same time"),
                byHand.map(h =>
                  <.div(^.key := h.timeEntryId, s"${h.date}: ${hoursMinutes(h.minutes * 60_000)} ${h.taskName} by ${h.userName}: ${h.notes} (${h.billedStatus})")
                ).toVdomArray
              )),
              entries.zip(minutes).zipWithIndex.map { case ((e, billed), i) => entry(p, s, part, e, i, billed) }.toVdomArray
            )
      )

    def render(p: Props, s: State): VdomElement =
      val billed  = minutesOf(p, s)
      val ready   = p.parts.flatMap(part =>
        s.entries(part.root).zip(billed.getOrElse(part.root, Vector.empty)).filter(_._1.sent.isEmpty).map((e, minutes) => e.notes -> minutes)
      )
      val waiting = p.parts.exists(part => s.stages.getOrElse(part.root, Stage.Preparing) == Stage.Preparing)
      val inZoho  = ready.count(_._2 > 0)
      val minutes = ready.map(_._2).sum
      <.div(
        <.div(^.className := "fixed inset-0 z-[79] bg-black/20", ^.onClick --> close),
        <.div(
          ^.role      := "dialog",
          ^.className := "fixed z-[80] flex max-h-[90vh] flex-col gap-3 rounded-md border border-border bg-card p-3 text-xs shadow-lg",
          ^.style     := js.Dynamic.literal("left" -> "50%", "top" -> "5vh", "transform" -> "translateX(-50%)", "width" -> "min(96vw, 46rem)"),
          <.div(
            ^.className := "min-h-0 flex-1 space-y-4 overflow-auto",
            p.parts.map(part => partView(p, s, part, billed.getOrElse(part.root, Vector.empty))).toVdomArray
          ),
          s.failure.map(why =>
            banner(
              "error",
              <.div(why),
              <.button(^.`type` := "button", ^.className := buttonClass + " mt-2", ^.onClick --> prepareAgain, "Prepare these again").when(ready.nonEmpty)
            )
          ),
          <.div(
            ^.className := "flex shrink-0 items-center gap-2 border-t border-border pt-2",
            <.button(
              ^.`type`    := "button",
              ^.className := primaryButtonClass,
              ^.disabled  := (waiting || s.sending || ready.isEmpty || ready.exists((notes, _) => notes.trim.isEmpty || tooLong(notes))),
              ^.onClick --> send,
              if s.sending then "Sending…"
              else if waiting || ready.isEmpty then "Send to Zoho"
              else if ready.nonEmpty && inZoho == 0 then "Mark as done"
              else s"Send ${if inZoho == 1 then "1 entry" else s"$inZoho entries"} to Zoho, ${hoursMinutes(minutes * 60_000)}"
            ),
            <.button(^.`type` := "button", ^.className := buttonClass, ^.disabled := s.sending, ^.onClick --> close, "Cancel (Esc)")
          )
        )
      )

  val Component = ScalaComponent
    .builder[Props]("EntriesDialog")
    .initialState(State(Map.empty, sending = false, failure = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(_.backend.start)
    .componentWillUnmount(_.backend.stop)
    .build
