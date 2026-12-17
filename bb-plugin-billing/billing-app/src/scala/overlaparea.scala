package billingapp

import activitycore.{Signal, SignalKind}
import billingcore.{Allocation, Durations, OverlapArea, StretchEvidence}
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import org.scalajs.dom

import scala.scalajs.js

/** The signal kinds, in their lanes left to right when they need lanes, each with its dot's colour and what it means.
  */
private[billingapp] val SignalLanes = Vector(
  ("speech", "bg-sky-500", "you spoke to the thread"),
  ("playback", "bg-violet-500", "a reply was read aloud to you"),
  ("message", "bg-emerald-500", "you sent a typed message"),
  ("view", "bg-amber-500", "the thread's pane had the keyboard focus while you were active"),
  ("turn", "bg-zinc-400", "the agent ran a turn")
)

/** Shared stretches that lie close together, as one timeline: a column per thread showing what the user did in it, to
  * the second, with what was said in it, and each shared stretch a band across the columns of its threads. A click in
  * a thread's column inside a band gives that stretch to the thread.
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
    def toDecide: Boolean = decision.isEmpty && billable.nonEmpty

  /** A message in one of the area's threads: the user's, or the agent's reply. */
  final case class Said(threadId: String, at: Long, byUser: Boolean, text: String)

  final case class Props(
    shared: Vector[Shared],
    title: String => String,
    /** Every signal of the session; the ones around the area are picked here. */
    signals: Vector[Signal],
    /** What was said in the area's threads around it. */
    said: Vector[Said],
    timeZone: String,
    busy: Boolean,
    /** Why the last decision was refused, if it was. */
    error: Option[String],
    decide: (String, Allocation) => Callback,
    undo: String => Callback,
    openThread: String => Callback,
    close: Callback)

  final case class State(splitting: Option[String], minutes: Map[String, String], error: Option[String])

  // A colour is a kind of activity, whether it fills a box (a span, as long as it lasted) or draws a line across the
  // column (a moment: a message). Spans at the same time share the box side by side. The thread that has a stretch is
  // outlined in green; a thread not in it is hatched. Whether a stretch is still to decide is said only at its edge.
  private val NotInIt   = "repeating-linear-gradient(45deg, rgb(161 161 170 / 0.25) 0 4px, transparent 4px 8px)"
  private val Undecided = "rgb(244 63 94 / 0.10)"
  private val HasLine   = "rgb(22 163 74)"
  private val link      = "underline text-muted-foreground hover:text-foreground disabled:opacity-50"

  /** Each kind of span: its fill, the strong colour of its name, and its name. */
  private val Spans = Vector(
    SignalKind.Speech   -> ("rgb(14 165 233 / 0.35)", "rgb(3 105 161)", "You spoke"),
    SignalKind.Playback -> ("rgb(139 92 246 / 0.30)", "rgb(109 40 217)", "Reply read aloud"),
    SignalKind.View     -> ("rgb(245 158 11 / 0.30)", "rgb(180 83 9)", "In focus"),
    SignalKind.Turn     -> ("rgb(161 161 170 / 0.30)", "rgb(82 82 91)", "Agent at work")
  )

  /** The line of each kind of moment. */
  private val You   = "rgb(5 150 105)"
  private val Agent = "rgb(113 113 122)"

  /** The fills of spans at the same time, side by side across the box. */
  private def fills(colours: Vector[String]): Vector[String] =
    colours.zipWithIndex.map { (c, i) =>
      val a = 100.0 * i / colours.length
      val b = 100.0 * (i + 1) / colours.length
      s"linear-gradient(to right, transparent $a%, $c $a%, $c $b%, transparent $b%)"
    }

  /** The least height of a band, so its decision and choices fit beside it, and of a row with something said in it. */
  private val BandMinPx = 58.0
  private val SaidMinPx = 44.0

  /** What each look means, at the top. */
  private def key: VdomNode =
    def swatch(style: js.Object, words: String) =
      <.span(
        ^.key       := words,
        ^.className := "flex items-center gap-1",
        <.span(^.className := "inline-block h-3 w-5 shrink-0 rounded-sm border border-border", ^.style := style),
        words
      )
    <.div(
      ^.className := "flex flex-wrap gap-x-3 gap-y-1 text-[11px] text-muted-foreground",
      Spans.map((_, look) => swatch(js.Dynamic.literal("background" -> look._1), look._3)).toVdomArray,
      swatch(js.Dynamic.literal("boxShadow" -> s"inset 0 2px 0 $You"), "you sent a message"),
      swatch(js.Dynamic.literal("boxShadow" -> s"inset 0 2px 0 $Agent"), "the agent replied"),
      swatch(js.Dynamic.literal("boxShadow" -> s"inset 0 0 0 2px $HasLine"), "has the stretch"),
      swatch(js.Dynamic.literal("backgroundImage" -> NotInIt), "not part of the stretch")
    )

  final class Backend($ : BackendScope[Props, State]):
    private val onKey: js.Function1[dom.KeyboardEvent, Unit] = e =>
      if e.key == "Escape" then $.props.flatMap(_.close).runNow()

    def listen: Callback = Callback(dom.window.addEventListener("keydown", onKey))
    def unlisten: Callback = Callback(dom.window.removeEventListener("keydown", onKey))

    /** Scrolls the timeline to the next stretch still to decide below what is in view, else the first. */
    private def nextToDecide(e: ReactMouseEvent): Callback =
      Callback {
        val dialog = e.currentTarget.asInstanceOf[dom.Element].closest("[data-overlap-area]")
        val body   = dialog.querySelector("[data-overlap-body]")
        val bands  = dialog.querySelectorAll("[data-to-decide=true]")
        val top    = body.getBoundingClientRect().top
        val all    = (0 until bands.length).map(bands(_))
        all.find(_.getBoundingClientRect().top > top + 80).orElse(all.headOption)
          .foreach(_.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal("block" -> "center")))
      }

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
          else <.span(^.className := "font-semibold text-rose-700", "to decide: click a column")
        case Some(Allocation.WholeTo(t))   => <.span(^.className := "text-green-700", s"→ ${p.title(t)}")
        case Some(Allocation.Nobody)       => <.span(^.className := "text-green-700", "→ nobody")
        case Some(Allocation.Portions(ms)) =>
          <.span(
            ^.className := "text-green-700",
            ms.toVector.sortBy(_._1).map((t, v) => s"${p.title(t)} ${Durations.short(v)}").mkString("split: ", ", ", "")
          )
      <.div(
        ^.className := "space-y-0.5 overflow-hidden px-1.5 py-1 text-[11px] leading-tight",
        <.div(^.className := "truncate", <.span(^.className := "font-medium", s"${Durations.short(sh.durationMs)} "), state),
        <.div(
          ^.className := "truncate text-muted-foreground",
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
      val lanes    = p.shared.flatMap(_.threadIds).distinct
        // Columns in order of each thread's first signal in the area, so the eye runs left to right with time.
        .sortBy(t => evidence.filter(_.threadId == t).map(_.start).minOption.getOrElse(Long.MaxValue))
      val said     = p.said.filter(m => lanes.contains(m.threadId) && m.at >= start && m.at < end)
      val rows     = OverlapArea.rows(
        start,
        end,
        evidence.flatMap(g => Seq(g.start, g.end)) ++ p.shared.flatMap(sh => Seq(sh.start, sh.end)) ++ said.map(_.at)
      )
      // A row's height grows with its length; one with something said gets room for it, and each band's first row
      // grows so the band is tall enough for its decision and choices.
      val heights  =
        val base = rows.map((a, b) => OverlapArea.heightPx(b - a)).toArray
        rows.zipWithIndex.foreach { case ((a, b), i) => if said.exists(m => m.at >= a && m.at < b) then base(i) = math.max(base(i), SaidMinPx) }
        p.shared.foreach { sh =>
          val in = rows.indices.filter(i => sh.start <= rows(i)._1 && rows(i)._2 <= sh.end)
          val h  = in.map(base).sum
          in.headOption.foreach(first => if h < BandMinPx then base(first) += BandMinPx - h)
        }
        base.toVector
      val toDecide = p.shared.count(_.toDecide)
      def sharedAt(from: Long, to: Long): Option[Shared] = p.shared.find(sh => sh.start <= from && to <= sh.end)

      def cell(t: String, column: Int, row: Int, from: Long, to: Long): VdomNode =
        val covering  = evidence.filter(g => g.threadId == t && g.end > g.start && g.start < to && g.end > from)
        val kinds     = Spans.filter((k, _) => covering.exists(_.kind == k))
        val begins    = Spans.filter((k, _) => covering.exists(g => g.kind == k && g.start == from))
        val messages  = said.filter(m => m.threadId == t && m.at >= from && m.at < to)
        val band      = sharedAt(from, to)
        val member    = band.exists(_.threadIds.contains(t))
        val has       = band.flatMap(_.decision).exists {
          case Allocation.WholeTo(x)   => x == t
          case Allocation.Portions(ms) => ms.get(t).exists(_ > 0)
          case Allocation.Nobody       => false
        }
        // What a click here would make the decision: take the stretch back from this thread, or give it to it.
        val next      = band.map(sh => if sh.decision.contains(Allocation.WholeTo(t)) then None else Some(Allocation.WholeTo(t)))
        val clickable = member && !p.busy && band.zip(next).exists((sh, n) => sh.allows(n))
        // The green outline goes round the thread's whole part of the stretch: its sides on every row, its top and
        // bottom on the stretch's first and last rows.
        val outline   = if !has then Vector.empty else
          Vector(s"inset 2px 0 0 $HasLine", s"inset -2px 0 0 $HasLine") ++
            band.filter(_.start == from).map(_ => s"inset 0 2px 0 $HasLine") ++
            band.filter(_.end == to).map(_ => s"inset 0 -2px 0 $HasLine")
        val shadows   = outline ++ messages.headOption.map(m => s"inset 0 2px 0 ${if m.byUser then You else Agent}")
        val layers    = fills(kinds.map(_._2._1)) ++ Option.when(band.nonEmpty && !member)(NotInIt)
        <.div(
          ^.key       := s"$t-$row",
          ^.className := "overflow-hidden border-l border-border px-1.5 py-0.5 text-[10px] leading-tight" +
            (if clickable then " cursor-pointer hover:outline hover:outline-2 hover:outline-primary" else ""),
          ^.style     := js.Dynamic.literal(
            "gridRow"         -> (row + 2),
            "gridColumn"      -> (column + 2),
            "backgroundImage" -> (if layers.isEmpty then "none" else layers.mkString(", ")),
            "opacity"         -> (if band.isEmpty then 0.6 else 1),
            "boxShadow"       -> (if shadows.isEmpty then "none" else shadows.mkString(", "))
          ),
          band.filter(_ => clickable).map(sh =>
            ^.onClick --> (if sh.decision.contains(Allocation.WholeTo(t)) then p.undo(sh.id)
                           else p.decide(sh.id, Allocation.WholeTo(t)))
          ).whenDefined,
          begins.map((k, look) =>
            <.div(^.key := k.name, ^.className := "font-medium", ^.style := js.Dynamic.literal("color" -> look._2), look._3)
          ).toVdomArray,
          messages.map(m =>
            <.div(
              ^.key       := s"${m.at}",
              ^.className := "line-clamp-3 break-words",
              ^.style     := js.Dynamic.literal("color" -> (if m.byUser then You else Agent)),
              s"${if m.byUser then "You" else "Agent"}: ${m.text}"
            )
          ).toVdomArray
        )

      <.div(
        VdomAttr("data-overlap-area") := "",
        ^.className := "flex min-h-0 flex-1 flex-col",
        // Always in view, however far the timeline is scrolled.
        <.div(
          ^.className := "shrink-0 space-y-2 border-b border-border pb-2",
          <.div(
            ^.className := "flex flex-wrap items-center gap-2",
            <.span(
              ^.className := "text-sm font-medium",
              s"Shared time ${clockSeconds(start.toDouble, p.timeZone)}–${clockSeconds(end.toDouble, p.timeZone)}"
            ),
            <.span(
              ^.className := (if toDecide > 0 then "rounded bg-rose-100 px-1.5 py-0.5 font-semibold text-rose-800"
                              else "rounded bg-green-100 px-1.5 py-0.5 text-green-800"),
              if toDecide > 0 then s"$toDecide of ${p.shared.length} to decide" else "all decided"
            ),
            <.button(
              ^.`type`    := "button",
              ^.className := buttonClass,
              ^.onClick ==> nextToDecide,
              "Next to decide ↓"
            ).when(toDecide > 0),
            <.button(
              ^.`type`    := "button",
              ^.className := buttonClass + " ml-auto",
              ^.onClick --> p.close,
              "Close (Esc)"
            )
          ),
          <.div(
            ^.className := "text-muted-foreground",
            "Each band is a shared stretch. Click a thread's column inside a band to give it that stretch; click it again " +
              "to take it back."
          ),
          key,
          p.error.map(e => banner("error", e))
        ),
        <.div(
          VdomAttr("data-overlap-body") := "",
          ^.className := "min-h-0 flex-1 overflow-auto",
          <.div(
            ^.className := "grid border-b border-border",
            ^.style     := js.Dynamic.literal(
              "gridTemplateColumns" -> s"5.5rem repeat(${lanes.length}, minmax(9rem, 1fr)) 11rem",
              "gridTemplateRows"    -> ("auto" +: heights.map(h => s"${h}px")).mkString(" ")
            ),
            <.div(^.key := "corner", ^.className := "sticky top-0 z-10 border-b border-border bg-card", ^.style := js.Dynamic.literal("gridRow" -> 1, "gridColumn" -> 1)),
            lanes.zipWithIndex.map((t, i) =>
              <.button(
                ^.key       := s"head-$t",
                ^.`type`    := "button",
                ^.className := "sticky top-0 z-10 border-b border-l border-border bg-card px-1 py-1 text-left text-[11px] font-medium leading-tight hover:underline",
                ^.style     := js.Dynamic.literal("gridRow" -> 1, "gridColumn" -> (i + 2)),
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
                VdomAttr("data-to-decide") := sh.toDecide.toString,
                ^.className := "border-y border-l border-border",
                ^.style     := js.Dynamic.literal(
                  "gridColumn"      -> (lanes.length + 2),
                  "gridRow"         -> s"${first + 2} / span ${math.max(span, 1)}",
                  "backgroundColor" -> (if sh.toDecide then Undecided else "transparent"),
                  "borderLeft"      -> (if sh.toDecide then "3px solid rgb(225 29 72)" else "")
                ),
                bandEnd(p, s, sh)
              )
            }.toVdomArray
          )
        )
      )

  val Component = ScalaComponent
    .builder[Props]("OverlapAreaView")
    .initialState(State(splitting = None, minutes = Map.empty, error = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(_.backend.listen)
    .componentWillUnmount(_.backend.unlisten)
    .build
