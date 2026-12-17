package billingapp

import activitycore.{Signal, SignalKind}
import billingcore.{Allocation, Durations, OverlapArea, StretchEvidence}
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*

import scala.scalajs.js

/** The signal kinds, in their lanes left to right when they need lanes, each with its dot's colour and what it means.
  */
private[billingapp] val SignalLanes = Vector(
  ("speech", "bg-sky-500", "you spoke to the thread"),
  ("playback", "bg-violet-500", "a reply was read aloud to you"),
  ("message", "bg-emerald-500", "you sent a typed message"),
  ("view", "bg-amber-500", "the thread was on screen while you were active"),
  ("turn", "bg-zinc-400", "the agent ran a turn")
)

/** Shared stretches that lie close together, as one timeline: a column per thread showing what the user did in it, to
  * the second, and each shared stretch a band across the columns of its threads. A click in a thread's column inside a
  * band gives that stretch to the thread.
  */
object OverlapAreaView:
  /** One shared stretch of the area (back-to-back pieces with the same threads and decision count as one). */
  final case class Shared(
    id: String,
    start: Long,
    end: Long,
    threadIds: Vector[String],
    /** The threads that are client work. */
    billable: Set[String],
    decision: Option[Allocation],
    /** The threads whose time in it was already sent to Zoho. */
    sentFor: Set[String],
    /** Whether its decision may become this now (none: undecided), given what was sent. */
    allows: Option[Allocation] => Boolean):
    def durationMs: Long = end - start

  final case class Props(
    shared: Vector[Shared],
    title: String => String,
    /** Every signal of the session; the ones around the area are picked here. */
    signals: Vector[Signal],
    timeZone: String,
    busy: Boolean,
    decide: (String, Allocation) => Callback,
    undo: String => Callback,
    openThread: String => Callback,
    close: Callback)

  final case class State(splitting: Option[String], minutes: Map[String, String], error: Option[String])

  /** A signal's fill in its thread's column, and the words for it where it begins. */
  private def look(kind: SignalKind): (String, String) =
    kind match
      case SignalKind.View     => ("rgb(245 158 11 / 0.35)", "on screen")
      case SignalKind.Speech   => ("rgb(14 165 233 / 0.45)", "you spoke")
      case SignalKind.Playback => ("rgb(139 92 246 / 0.35)", "reply read aloud")
      case SignalKind.Message  => ("rgb(16 185 129 / 0.6)", "you wrote")
      case SignalKind.Turn     => ("rgb(161 161 170 / 0.3)", "agent at work")

  /** Which kind fills a cell two signals cover: what the user did over what they heard. */
  private val Precedence = Vector(SignalKind.Speech, SignalKind.View, SignalKind.Playback, SignalKind.Turn)

  private val NotInIt = "repeating-linear-gradient(45deg, rgb(161 161 170 / 0.25) 0 4px, transparent 4px 8px)"
  private val Band    = "rgb(245 158 11 / 0.08)"
  private val link    = "underline text-muted-foreground hover:text-foreground disabled:opacity-50"

  final class Backend($ : BackendScope[Props, State]):
    private def saveSplit(p: Props, s: State, sh: Shared): Callback =
      val parsed =
        sh.threadIds.map(t => t -> s.minutes.get(t).map(_.trim).filter(_.nonEmpty).fold(Option(0.0))(_.toDoubleOption))
      if parsed.exists(_._2.isEmpty) then $.modState(_.copy(error = Some("minutes must be numbers")))
      else
        val ms = parsed.collect { case (t, Some(v)) if v > 0 => t -> (v * 60_000).round }.toMap
        if ms.values.sum > sh.durationMs then $.modState(_.copy(error = Some("more than the stretch holds")))
        else p.decide(sh.id, Allocation.Portions(ms)) >> $.modState(_.copy(splitting = None, error = None))

    /** The band's right edge: how long the stretch is, what was decided, and the choices no column makes. */
    private def bandEnd(p: Props, s: State, sh: Shared): VdomNode =
      val state = sh.decision match
        case None                          =>
          if sh.billable.isEmpty then <.span(^.className := "text-muted-foreground", "no client thread")
          else <.span(^.className := "text-amber-600", "to decide")
        case Some(Allocation.WholeTo(t))   => <.span(^.className := "text-green-600", s"→ ${p.title(t)}")
        case Some(Allocation.Nobody)       => <.span(^.className := "text-green-600", "→ nobody")
        case Some(Allocation.Portions(ms)) =>
          <.span(
            ^.className := "text-green-600",
            ms.toVector.sortBy(_._1).map((t, v) => s"${p.title(t)} ${Durations.short(v)}").mkString("split: ", ", ", "")
          )
      <.div(
        ^.className := "space-y-0.5 px-1.5 py-0.5 text-[11px] leading-tight",
        <.span(^.className := "font-medium", s"${Durations.short(sh.durationMs)} "),
        state,
        <.div(
          ^.className := "text-muted-foreground",
          s"already sent for ${sh.sentFor.toVector.map(p.title).sorted.mkString(", ")}"
        ).when(sh.sentFor.nonEmpty),
        <.div(
          ^.className := "flex flex-wrap gap-x-2",
          <.button(
            ^.`type`    := "button",
            ^.className := link,
            ^.disabled  := p.busy,
            ^.onClick --> p.decide(sh.id, Allocation.Nobody),
            "nobody"
          ).when(!sh.decision.contains(Allocation.Nobody) && sh.allows(Some(Allocation.Nobody))),
          <.button(
            ^.`type`    := "button",
            ^.className := link,
            ^.disabled  := p.busy,
            ^.onClick --> $.modState(st =>
              st.copy(splitting = if st.splitting.contains(sh.id) then None else Some(sh.id), error = None)
            ),
            "split…"
          ).when(sh.sentFor.isEmpty),
          <.button(^.`type` := "button", ^.className := link, ^.disabled := p.busy, ^.onClick --> p.undo(sh.id), "undo")
            .when(sh.decision.nonEmpty && sh.allows(None))
        ),
        <.div(
          ^.className := "space-y-1 pt-1",
          sh.threadIds.map(t =>
            <.label(
              ^.key       := t,
              ^.className := "flex items-center gap-1",
              <.input(
                ^.className   := "w-12 rounded border border-input bg-background px-1",
                ^.placeholder := "min",
                ^.value       := s.minutes.getOrElse(t, ""),
                ^.onChange ==> ((e: ReactEventFromInput) =>
                  val v = e.target.value
                  $.modState(st => st.copy(minutes = st.minutes.updated(t, v)))
                )
              ),
              <.span(^.className := "truncate", p.title(t))
            )
          ).toVdomArray,
          <.button(^.`type` := "button", ^.className := link, ^.disabled := p.busy, ^.onClick --> saveSplit(p, s, sh), "save split"),
          s.error.map(m => <.div(^.className := "text-destructive", m))
        ).when(s.splitting.contains(sh.id))
      )

    def render(p: Props, s: State): VdomElement =
      val evidence = p.shared.flatMap(sh => StretchEvidence.around(p.signals, sh.threadIds.toSet, sh.start, sh.end))
        .distinctBy(_.id)
      val start    = (evidence.map(_.start) ++ p.shared.map(_.start)).min
      val end      = (evidence.map(_.end) ++ p.shared.map(_.end)).max
      val rows     = OverlapArea.rows(start, end, evidence.flatMap(g => Seq(g.start, g.end)) ++ p.shared.flatMap(sh => Seq(sh.start, sh.end)))
      // Columns in order of each thread's first signal in the area, so the eye runs left to right with time.
      val lanes    = p.shared.flatMap(_.threadIds).distinct
        .sortBy(t => evidence.filter(_.threadId == t).map(_.start).minOption.getOrElse(Long.MaxValue))
      val toDecide = p.shared.count(sh => sh.decision.isEmpty && sh.billable.nonEmpty)
      def sharedAt(from: Long, to: Long): Option[Shared] = p.shared.find(sh => sh.start <= from && to <= sh.end)

      def cell(t: String, column: Int, row: Int, from: Long, to: Long): VdomNode =
        val covering   = evidence.filter(g => g.threadId == t && g.end > g.start && g.start < to && g.end > from)
        val wrote      = evidence.exists(g => g.threadId == t && g.end == g.start && g.start == from)
        val fill       = Precedence.find(k => covering.exists(_.kind == k)).map(look(_)._1)
        val words      = covering.filter(_.start == from).map(g => look(g.kind)._2) ++ Option.when(wrote)("you wrote")
        val band       = sharedAt(from, to)
        val member     = band.exists(_.threadIds.contains(t))
        val chosen     = band.flatMap(_.decision).exists {
          case Allocation.WholeTo(x)   => x == t
          case Allocation.Portions(ms) => ms.get(t).exists(_ > 0)
          case Allocation.Nobody       => false
        }
        val passedOver = band.exists(_.decision.nonEmpty) && !chosen
        // What a click here would make the decision: take the stretch back from this thread, or give it to it.
        val next       = band.map(sh => if sh.decision.contains(Allocation.WholeTo(t)) then None else Some(Allocation.WholeTo(t)))
        val clickable  = member && !p.busy && band.zip(next).exists((sh, n) => sh.allows(n))
        val layers     =
          Vector(fill.map(c => s"linear-gradient($c, $c)"), Option.when(band.nonEmpty && !member)(NotInIt)).flatten
        <.div(
          ^.key       := s"$t-$row",
          ^.className := "overflow-hidden border-l border-border px-1 text-[10px] leading-tight" +
            (if clickable then " cursor-pointer hover:outline hover:outline-2 hover:outline-primary" else ""),
          ^.style     := js.Dynamic.literal(
            "gridRow"         -> (row + 2),
            "gridColumn"      -> (column + 2),
            "backgroundColor" -> (if band.nonEmpty then Band else "transparent"),
            "backgroundImage" -> (if layers.isEmpty then "none" else layers.mkString(", ")),
            "opacity"         -> (if band.isEmpty then 0.55 else if passedOver && member then 0.45 else 1),
            "boxShadow"       -> (if chosen then "inset 0 0 0 2px rgb(22 163 74)" else "none")
          ),
          ^.title     := band.filter(_ => member).fold("")(sh =>
            if !clickable && sh.sentFor.nonEmpty then
              s"Already sent for ${sh.sentFor.toVector.map(p.title).sorted.mkString(", ")}: undo that send to change this."
            else if sh.decision.contains(Allocation.WholeTo(t)) then s"${p.title(t)} has this stretch. Click to take it back."
            else s"Give these ${Durations.short(sh.durationMs)} to ${p.title(t)}"
          ),
          band.filter(_ => clickable).map(sh =>
            ^.onClick --> (if sh.decision.contains(Allocation.WholeTo(t)) then p.undo(sh.id)
                           else p.decide(sh.id, Allocation.WholeTo(t)))
          ).whenDefined,
          words.mkString(", ")
        )

      <.div(
        ^.className := "space-y-2",
        <.div(
          ^.className := "flex items-center gap-2",
          <.span(
            ^.className := "font-medium",
            s"Shared time ${clockSeconds(start.toDouble, p.timeZone)}–${clockSeconds(end.toDouble, p.timeZone)}"
          ),
          <.span(^.className := "text-muted-foreground", s"${p.shared.length} shared stretches, $toDecide to decide"),
          <.button(
            ^.`type`    := "button",
            ^.className := "ml-auto rounded px-1 text-muted-foreground hover:bg-muted",
            ^.onClick --> p.close,
            "✕"
          )
        ),
        <.div(
          ^.className := "text-muted-foreground",
          "Each shaded band is a shared stretch. Click a thread's column inside a band to give it that stretch; click " +
            "again to take it back. A hatched column is not part of that stretch."
        ),
        <.div(
          ^.className := "grid border-y border-border",
          ^.style     := js.Dynamic.literal(
            "gridTemplateColumns" -> s"5.5rem repeat(${lanes.length}, minmax(6.5rem, 1fr)) 10rem",
            "gridTemplateRows"    -> ("auto" +: rows.map((a, b) => s"${OverlapArea.heightPx(b - a)}px")).mkString(" ")
          ),
          <.div(^.key := "corner", ^.className := "sticky top-0 z-10 border-b border-border bg-card", ^.style := js.Dynamic.literal("gridRow" -> 1, "gridColumn" -> 1)),
          lanes.zipWithIndex.map((t, i) =>
            <.div(
              ^.key       := s"head-$t",
              ^.role      := "button",
              ^.tabIndex  := 0,
              ^.className := "sticky top-0 z-10 cursor-pointer border-b border-l border-border bg-card px-1 py-1 text-[11px] font-medium leading-tight hover:underline",
              ^.style     := js.Dynamic.literal("gridRow" -> 1, "gridColumn" -> (i + 2)),
              ^.title     := "Open this thread",
              ^.onClick --> p.openThread(t),
              p.title(t)
            )
          ).toVdomArray,
          <.div(
            ^.key       := "corner-end",
            ^.className := "sticky top-0 z-10 border-b border-l border-border bg-card",
            ^.style     := js.Dynamic.literal("gridRow" -> 1, "gridColumn" -> (lanes.length + 2))
          ),
          rows.zipWithIndex.map { case ((from, _), i) =>
            <.div(
              ^.key       := s"time-$i",
              ^.className := "pr-1 text-right text-[10px] tabular-nums " +
                (if p.shared.exists(_.start == from) then "font-medium" else "text-muted-foreground"),
              ^.style     := js.Dynamic.literal("gridRow" -> (i + 2), "gridColumn" -> 1),
              clockSeconds(from.toDouble, p.timeZone)
            )
          }.toVdomArray,
          (for
            ((from, to), i) <- rows.zipWithIndex
            (t, j)          <- lanes.zipWithIndex
          yield cell(t, j, i, from, to)).toVdomArray,
          p.shared.map { sh =>
            val first = rows.indexWhere(_._1 == sh.start)
            val span  = rows.count(r => sh.start <= r._1 && r._2 <= sh.end)
            <.div(
              ^.key       := s"end-${sh.id}",
              ^.className := "border-y border-l border-border",
              ^.style     := js.Dynamic.literal(
                "gridColumn"      -> (lanes.length + 2),
                "gridRow"         -> s"${first + 2} / span ${math.max(span, 1)}",
                "backgroundColor" -> Band
              ),
              bandEnd(p, s, sh)
            )
          }.toVdomArray
        )
      )

  val Component = ScalaComponent
    .builder[Props]("OverlapAreaView")
    .initialState(State(splitting = None, minutes = Map.empty, error = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .build
