package billingapp

import activitycore.{Signal, SignalKind}
import billingcore.{Allocation, Durations, StretchEvidence}
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*

/** The signal kinds, in their lanes left to right when they need lanes, each with its dot's colour and what it means.
  */
private[billingapp] val SignalLanes = Vector(
  ("speech", "bg-sky-500", "you spoke to the thread"),
  ("playback", "bg-violet-500", "a reply was read aloud to you"),
  ("message", "bg-emerald-500", "you sent a typed message"),
  ("view", "bg-amber-500", "the thread was on screen while you were active"),
  ("turn", "bg-zinc-400", "the agent ran a turn")
)

/** One shared stretch as a single timeline: what the user did around it, to the second, ending in the step that says
  * who gets it.
  */
object SharedDecision:
  final case class Props(
    start: Long,
    end: Long,
    threadIds: Vector[String],
    title: String => String,
    /** The threads that are client work. */
    billable: Set[String],
    decision: Option[Allocation],
    /** Every signal of the session; the ones around the stretch are picked here. */
    signals: Vector[Signal],
    timeZone: String,
    busy: Boolean,
    decide: Allocation => Callback,
    undo: Callback,
    openThread: String => Callback,
    close: Callback):
    def durationMs: Long = end - start

  final case class State(splitting: Boolean, minutes: Map[String, String], error: Option[String])

  private val chip     = "rounded-full border border-border px-2 py-0.5 hover:bg-accent disabled:cursor-not-allowed disabled:opacity-50"
  private val chosen   = "rounded-full border border-primary bg-primary px-2 py-0.5 text-primary-foreground"
  private val timeCell = "w-[5.5rem] shrink-0 tabular-nums"

  final class Backend($ : BackendScope[Props, State]):
    /** The thread's name, a click opening it. Text rather than a button, which browsers lay out as a box whatever its
      * display, so a long name wraps with the sentence around it.
      */
    private def thread(p: Props, id: String): VdomNode =
      <.span(
        ^.role      := "button",
        ^.tabIndex  := 0,
        ^.className := "cursor-pointer font-medium hover:underline",
        ^.title     := "Open this thread",
        ^.onClick --> p.openThread(id),
        ^.onKeyDown ==> ((e: ReactKeyboardEvent) => p.openThread(id).when_(e.key == "Enter")),
        p.title(id)
      )

    /** What a signal says the user did, with the thread's name in it. */
    private def what(p: Props, g: Signal): TagMod =
      val t = thread(p, g.threadId)
      g.kind match
        case SignalKind.View     => TagMod(t, " on screen")
        case SignalKind.Speech   => TagMod("You spoke to ", t)
        case SignalKind.Message  => TagMod("You wrote to ", t)
        case SignalKind.Playback => TagMod("A reply in ", t, " read aloud")
        case SignalKind.Turn     => TagMod("The agent at work in ", t)

    private def line(p: Props, g: Signal): VdomNode =
      val inside = StretchEvidence.reachesInto(g, p.start, p.end)
      val lane   = SignalLanes.indexWhere(_._1 == g.kind.name)
      <.li(
        ^.key       := g.id,
        ^.className := s"flex items-baseline gap-2 px-1${if inside then "" else " text-muted-foreground opacity-70"}",
        <.span(^.className := timeCell, clockSeconds(g.start.toDouble, p.timeZone)),
        <.span(^.className := s"inline-block h-1.5 w-1.5 shrink-0 rounded-full ${SignalLanes(lane)._2}").when(lane >= 0),
        <.span(^.className := "min-w-0 flex-1", what(p, g)),
        <.span(
          ^.className := "shrink-0 tabular-nums text-muted-foreground",
          s"until ${clockSeconds(g.end.toDouble, p.timeZone)} (${Durations.short(g.end - g.start)})"
        ).when(g.end > g.start)
      )

    private def mark(p: Props, at: Long, words: String): VdomNode =
      <.li(
        ^.key       := s"mark-$words",
        ^.className := "flex gap-2 border-y border-amber-500/60 bg-amber-500/10 px-1 font-medium",
        <.span(^.className := timeCell, clockSeconds(at.toDouble, p.timeZone)),
        <.span(words)
      )

    private def saveSplit(p: Props, s: State): Callback =
      val parsed = p.threadIds.map(t => t -> s.minutes.get(t).map(_.trim).filter(_.nonEmpty).fold(Option(0.0))(_.toDoubleOption))
      if parsed.exists(_._2.isEmpty) then $.modState(_.copy(error = Some("minutes must be numbers")))
      else
        val ms = parsed.collect { case (t, Some(v)) if v > 0 => t -> (v * 60_000).round }.toMap
        if ms.values.sum > p.durationMs then $.modState(_.copy(error = Some("that is more than the stretch holds")))
        else p.decide(Allocation.Portions(ms)) >> $.modState(_.copy(splitting = false, error = None))

    /** The last step of the timeline: who gets the stretch, the choice made picked out. */
    private def decisionStep(p: Props, s: State): VdomNode =
      val choices = p.threadIds.map { t =>
        val picked = p.decision.contains(Allocation.WholeTo(t))
        <.button(
          ^.key       := t,
          ^.`type`    := "button",
          ^.className := (if picked then chosen else chip),
          ^.disabled  := p.busy,
          ^.onClick --> (if picked then Callback.empty else p.decide(Allocation.WholeTo(t))),
          p.title(t),
          <.span(^.className := "opacity-70", " (not client work)").when(!p.billable(t))
        )
      }
      val split   = p.decision.collect { case Allocation.Portions(ms) => ms }
      <.li(
        ^.key       := "decide",
        ^.className := "space-y-1.5 border-t border-border px-1 pt-2",
        <.div(^.className := "font-medium", s"Who gets these ${Durations.short(p.durationMs)}?"),
        if p.billable.isEmpty && p.decision.isEmpty then
          <.div(^.className := "text-muted-foreground", "No client thread is in it, so there is nothing to bill.")
        else
          TagMod(
            <.div(
              ^.className := "flex flex-wrap gap-1.5",
              choices.toVdomArray,
              <.button(
                ^.`type`    := "button",
                ^.className := (if p.decision.contains(Allocation.Nobody) then chosen else chip),
                ^.disabled  := p.busy,
                ^.onClick --> (if p.decision.contains(Allocation.Nobody) then Callback.empty else p.decide(Allocation.Nobody)),
                "Nobody"
              ),
              <.button(
                ^.`type`    := "button",
                ^.className := (if split.nonEmpty || s.splitting then chosen else chip),
                ^.disabled  := p.busy,
                ^.onClick --> $.modState(st => st.copy(splitting = !st.splitting, error = None)),
                "Split…"
              ),
              <.button(
                ^.`type`    := "button",
                ^.className := "px-1 text-muted-foreground underline disabled:opacity-50",
                ^.disabled  := p.busy,
                ^.onClick --> p.undo,
                "Undo"
              ).when(p.decision.nonEmpty)
            ),
            split.map(ms =>
              <.div(
                ^.className := "text-muted-foreground",
                ms.toVector.sortBy(_._1).map((t, v) => s"${p.title(t)} ${Durations.short(v)}").mkString("Split: ", ", ", "; the rest to nobody")
              )
            ),
            <.div(
              ^.className := "flex flex-wrap items-end gap-2",
              p.threadIds.map(t =>
                <.label(
                  ^.key       := t,
                  ^.className := "flex flex-col",
                  <.span(p.title(t)),
                  <.input(
                    ^.className   := "w-24 rounded-md border border-input bg-background px-2 py-1 outline-none focus-visible:ring-2 focus-visible:ring-ring",
                    ^.placeholder := "minutes",
                    ^.value       := s.minutes.getOrElse(t, ""),
                    ^.onChange ==> ((e: ReactEventFromInput) =>
                      val v = e.target.value
                      $.modState(st => st.copy(minutes = st.minutes.updated(t, v)))
                    )
                  )
                )
              ).toVdomArray,
              <.button(^.`type` := "button", ^.className := chip, ^.disabled := p.busy, ^.onClick --> saveSplit(p, s), "Save split"),
              s.error.map(m => <.span(^.className := "text-destructive", m))
            ).when(s.splitting)
          )
      )

    def render(p: Props, s: State): VdomElement =
      val lines           = StretchEvidence.around(p.signals, p.threadIds.toSet, p.start, p.end)
      val (before, rest)  = lines.span(_.start < p.start)
      val (during, after) = rest.span(_.start < p.end)
      <.div(
        ^.className := "space-y-2",
        <.div(
          ^.className := "flex items-center gap-2",
          <.span(
            ^.className := "font-medium",
            s"Shared ${clockSeconds(p.start.toDouble, p.timeZone)}–${clockSeconds(p.end.toDouble, p.timeZone)} · ${Durations.short(p.durationMs)}"
          ),
          <.button(
            ^.`type`    := "button",
            ^.className := "ml-auto rounded px-1 text-muted-foreground hover:bg-muted",
            ^.onClick --> p.close,
            "✕"
          )
        ),
        <.ul(
          ^.className := "space-y-0.5",
          before.map(line(p, _)).toVdomArray,
          mark(p, p.start, "Shared stretch starts"),
          during.map(line(p, _)).toVdomArray,
          mark(p, p.end, "Shared stretch ends"),
          after.map(line(p, _)).toVdomArray,
          <.li(^.className := "px-1 text-muted-foreground", "The recorder has no signals of these threads here.")
            .when(lines.isEmpty),
          decisionStep(p, s)
        )
      )

  val Component = ScalaComponent
    .builder[Props]("SharedDecision")
    .initialState(State(splitting = false, minutes = Map.empty, error = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .build
