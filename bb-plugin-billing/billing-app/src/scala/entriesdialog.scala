package billingapp

import billingcore.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*

import org.scalajs.dom

import scala.concurrent.Future
import scala.scalajs.js

/** The ticked stretches as the Zoho entries they will be sent as: one per piece of work, with its time and notes. It
  * asks for them when it opens, and sends exactly what it shows when confirmed.
  */
object EntriesDialog:
  /** The ticked stretches of one billing root, by key. */
  final case class Part(root: String, title: String, keys: Vector[String])

  /** `sent` is told of every submission made so far, each time some are, before anything after them is tried. */
  final case class Props(
    call: RpcCall,
    parts: Vector[Part],
    timeZone: String,
    /** Where the time went that the stretches with these keys gave away, if they gave any. */
    whereItWent: Set[String] => Option[String],
    sent: Vector[SubmissionRecord] => Callback,
    close: Callback)

  /** Where the entries of one part stand. */
  enum Stage:
    case Preparing
    case Failed(why: String)

    /** `notes` are the entries' notes as edited here, in the order of `plans`. */
    case Ready(plans: Vector[PlanJs], notes: Vector[String])

    /** They went out. */
    case Sent

  /** `began` is when it opened, `now` the time its clock reads while entries are being prepared. */
  final case class State(
    stages: Map[String, Stage],
    sending: Boolean,
    failure: Option[String],
    began: Double,
    now: Double)

  final class Backend($ : BackendScope[Props, State]):
    private var ticker: Option[js.timers.SetIntervalHandle]  = None
    private val onKey: js.Function1[dom.KeyboardEvent, Unit] = e => if e.key == "Escape" then close.runNow()

    def start: Callback =
      Callback {
        dom.window.addEventListener("keydown", onKey)
        ticker = Some(js.timers.setInterval(1000)($.modState(_.copy(now = js.Date.now())).runNow()))
      } >> $.props.flatMap(p => Callback.traverse(p.parts)(prepare))

    def stop: Callback =
      Callback {
        dom.window.removeEventListener("keydown", onKey)
        ticker.foreach(js.timers.clearInterval)
      }

    /** Closes it, unless entries are on their way to Zoho. */
    private def close: Callback = $.state.flatMap(s => $.props.flatMap(_.close).unless_(s.sending))

    private def stage(root: String, to: Stage): Callback =
      $.modState(s => s.copy(stages = s.stages.updated(root, to)))

    private def prepare(part: Part): Callback =
      $.props.flatMap(p =>
        $.modState(s => s.copy(stages = s.stages.updated(part.root, Stage.Preparing), failure = None, began = js.Date.now())) >>
          Callback.future(
            rpc(p.call, BillingRpc.PrepareEntries(part.root, subthreads = true, DraftPick.Keys(part.keys.toSet)))
              .map(r => stage(part.root, Stage.Ready(r.plans.toVector, r.plans.toVector.map(_.entries(0).notes))))
              .recover { case e => stage(part.root, Stage.Failed(errorMessage(e))) }
          )
      )

    private def edit(root: String, i: Int, text: String): Callback =
      $.modState(s =>
        s.stages.get(root) match
          case Some(Stage.Ready(plans, notes)) =>
            s.copy(stages = s.stages.updated(root, Stage.Ready(plans, notes.updated(i, text))))
          case _                               => s
      )

    private def toSend(plans: Vector[PlanJs], notes: Vector[String]): Vector[EntryToSend] =
      plans.zip(notes).map { (plan, text) =>
        val confirmed = confirmedOf(plan)
        EntryToSend(
          plan.windows.toVector.map(_.key).toSet,
          confirmed.copy(entries = confirmed.entries.map(_.copy(notes = text.trim)))
        )
      }

    /** Sends each part's entries in turn, stopping at the first that cannot be sent; closes once all are out. */
    private def send: Callback =
      $.props.zip($.state).flatMap { (p, s) =>
        val ready = p.parts.flatMap(part =>
          s.stages.get(part.root).collect { case Stage.Ready(plans, notes) => part -> toSend(plans, notes) }
        )
        def next(left: Vector[(Part, Vector[EntryToSend])], made: Vector[SubmissionRecord]): Callback =
          left match
            case (part, entries) +: rest =>
              Callback.future(
                rpc(p.call, BillingRpc.SubmitEntries(part.root, subthreads = true, entries))
                  .map { r =>
                    val all = made ++ records(r.submissions)
                    p.sent(all) >> (nullable(r.failure) match
                      case None      => stage(part.root, Stage.Sent) >> next(rest, all)
                      case Some(why) => stopped(part, why, some = r.submissions.length > 0))
                  }
                  .recover { case e => stopped(part, errorMessage(e), some = false) }
              )
            case _                       => $.modState(_.copy(sending = false)) >> p.close
        // What is left of the part is no longer what was prepared, once some of it went out.
        def stopped(part: Part, why: String, some: Boolean): Callback =
          $.modState(st =>
            st.copy(
              sending = false,
              failure = Some(why),
              stages = if some then st.stages.updated(part.root, Stage.Failed("Some of these were sent. Close this and look at what is left.")) else st.stages
            )
          )
        $.modState(_.copy(sending = true, failure = None)) >> next(ready, Vector.empty)
      }

    private def tooLong(notes: String): Boolean = notes.trim.length > ZohoEntries.NotesMaxLength

    private def entry(p: Props, s: State, part: Part, plan: PlanJs, i: Int, text: String): VdomNode =
      val e        = plan.entries(0)
      val nothing  = e.billedMinutes == 0
      val recorded = Durations.toTheSecond(e.exactMs.toLong)
      <.div(
        ^.key       := s"${part.root}-$i",
        ^.className := "space-y-1 rounded border border-border p-2",
        <.div(
          ^.className := "flex flex-wrap items-baseline gap-x-2",
          <.span(^.className := "font-medium", Words.dayLabel(e.day)),
          <.span(^.className := "text-sm font-semibold tabular-nums", if nothing then "Nothing new to bill" else hoursMinutes(e.billedMinutes * 60_000)),
          <.span(
            ^.className := "text-muted-foreground",
            p.whereItWent(plan.windows.toVector.map(_.key).toSet)
              .fold(s"$recorded recorded")(went => s"$recorded left of this thread's time; you gave $went")
          ),
          <.span(
            ^.className := "text-muted-foreground",
            plan.windows.toVector.sortBy(_.start).map(w => clock(w.start, p.timeZone)).mkString("from ", ", ", "")
          )
        ),
        if nothing && !tooLong(text) then
          <.div(
            "A day's time is rounded up to a whole minute once, and what is already billed for this day covers this. Nothing goes to Zoho for it, so the client will not see:",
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
        ).when(tooLong(text))
      )

    private def partView(p: Props, s: State, part: Part): VdomNode =
      <.div(
        ^.key       := part.root,
        ^.className := "space-y-2",
        <.div(^.className := "text-sm font-medium", part.title),
        s.stages.getOrElse(part.root, Stage.Preparing) match
          case Stage.Preparing           =>
            <.div(
              ^.className := "text-muted-foreground",
              s"Grouping ${part.keys.length} ${if part.keys.length == 1 then "stretch" else "stretches"} into entries… " +
                s"${math.max(0, ((s.now - s.began) / 1000).toInt)}s"
            )
          case Stage.Failed(why)         =>
            <.div(
              ^.className := "space-y-1",
              banner("error", why),
              <.button(^.`type` := "button", ^.className := buttonClass, ^.disabled := s.sending, ^.onClick --> prepare(part), "Try again")
            )
          case Stage.Sent                => <.div(^.className := "text-green-700", "Sent.")
          case Stage.Ready(plans, notes) =>
            val target = plans.headOption.flatMap(pl => nullable(pl.target))
            val byHand = plans.flatMap(_.handEntered.toVector).distinctBy(_.timeEntryId)
            React.Fragment(
              <.div(
                ^.className := "text-muted-foreground",
                target.fold("no Zoho project yet")(t => s"To ${t.customerName}: ${t.projectName} / ${t.taskName}")
              ),
              Option.when(byHand.nonEmpty)(<.div(
                ^.className := "space-y-0.5 rounded border border-amber-500/40 bg-amber-500/10 px-2 py-1",
                <.div(^.className := "font-medium", "Already in Zoho on these dates, not from bb: check that this is not the same time"),
                byHand.map(h =>
                  <.div(^.key := h.timeEntryId, s"${h.date}: ${hoursMinutes(h.minutes * 60_000)} ${h.taskName} by ${h.userName}: ${h.notes} (${h.billedStatus})")
                ).toVdomArray
              )),
              plans.zip(notes).zipWithIndex.map { case ((plan, text), i) => entry(p, s, part, plan, i, text) }.toVdomArray
            )
      )

    def render(p: Props, s: State): VdomElement =
      val ready   = s.stages.values.collect { case Stage.Ready(plans, notes) => plans.zip(notes) }.flatten.toVector
      val waiting = p.parts.exists(part => s.stages.getOrElse(part.root, Stage.Preparing) == Stage.Preparing)
      val inZoho  = ready.count(_._1.entries(0).billedMinutes > 0)
      val minutes = ready.map(_._1.entries(0).billedMinutes).sum
      <.div(
        <.div(^.className := "fixed inset-0 z-[79] bg-black/20", ^.onClick --> close),
        <.div(
          ^.role      := "dialog",
          ^.className := "fixed z-[80] flex max-h-[90vh] flex-col gap-3 rounded-md border border-border bg-card p-3 text-xs shadow-lg",
          ^.style     := js.Dynamic.literal("left" -> "50%", "top" -> "5vh", "transform" -> "translateX(-50%)", "width" -> "min(96vw, 46rem)"),
          <.div(
            ^.className := "min-h-0 flex-1 space-y-4 overflow-auto",
            p.parts.map(partView(p, s, _)).toVdomArray
          ),
          s.failure.map(banner("error", _)),
          <.div(
            ^.className := "flex shrink-0 items-center gap-2 border-t border-border pt-2",
            <.button(
              ^.`type`    := "button",
              ^.className := primaryButtonClass,
              ^.disabled  := (waiting || s.sending || ready.isEmpty || ready.exists((_, notes) => notes.trim.isEmpty || tooLong(notes))),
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
    .initialStateCallback(CallbackTo(js.Date.now()).map(now => State(Map.empty, sending = false, failure = None, now, now)))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(_.backend.start)
    .componentWillUnmount(_.backend.stop)
    .build
