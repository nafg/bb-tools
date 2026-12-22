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

  /** How far the deciding of a session's shared stretches is: how many are decided, of how many, and how long those
    * left last together.
    */
  final case class Progress(decided: Int, of: Int, leftMs: Long):
    def left: Int = of - decided

  final case class Props(
    shared: Vector[Shared],
    /** The stretch in view when the timeline opens. */
    openAt: String,
    /** Of the whole session, this area included. */
    progress: Progress,
    /** Opens the session's next area with a stretch to decide, if another has one. */
    nextArea: Option[Callback],
    title: String => String,
    /** Every signal of the session; the ones around the area are picked here. */
    signals: Vector[Signal],
    /** What was said in the area's threads around it. */
    said: Vector[Said],
    /** When each thread counted as present, as its recorded stretches: thread, start, end. */
    present: Vector[(String, Long, Long)],
    timeZone: String,
    busy: Boolean,
    /** Why the last decision was refused, if it was. */
    error: Option[String],
    decide: (String, Allocation) => Callback,
    undo: String => Callback,
    openThread: String => Callback,
    close: Callback)

  /** `pointing` is the thread's part of a stretch under the pointer, by stretch id and thread: the whole part shows
    * as what a click gives.
    */
  final case class State(
    splitting: Option[String],
    minutes: Map[String, String],
    error: Option[String],
    pointing: Option[(String, String)] = None)

  // Each thread's column has narrow tracks, one per kind of span in a fixed place, where a bar runs from the span's
  // start to its end, so spans at the same time run side by side; and beside them a lane where what was said is pinned
  // to its moment. A thread not part of a stretch is hatched there; dark lines mark where stretches begin and end.
  private val NotInIt   = "repeating-linear-gradient(45deg, rgb(161 161 170 / 0.25) 0 4px, transparent 4px 8px)"
  private val Undecided = "rgb(244 63 94 / 0.10)"
  private val Edge      = "rgb(82 82 91)"
  private val Has       = "rgb(22 163 74 / 0.12)"
  private val Grace     = "rgb(113 113 122)"
  private val link      = "underline text-muted-foreground hover:text-foreground disabled:opacity-50"

  /** The track of one kind of span: `left` and `width` are its place in a column, in pixels. */
  private final case class Track(kind: SignalKind, colour: String, name: String, left: Int, width: Int)

  /** The tracks, left to right. Speaking is the surest sign of whose time it was, so its track is the widest; the
    * agent's work says the least of what the user did, so its track is thin and pale.
    */
  private val Tracks: Vector[Track] =
    Vector(
      (SignalKind.Speech, "rgb(2 132 199)", "You spoke", 14),
      (SignalKind.Playback, "rgb(139 92 246)", "Reply read aloud", 6),
      (SignalKind.View, "rgb(245 158 11)", "Active", 5),
      (SignalKind.Turn, "rgb(161 161 170 / 0.6)", "Agent at work", 3)
    ).foldLeft(Vector.empty[Track]) { case (before, (kind, colour, name, width)) =>
      before :+ Track(kind, colour, name, before.lastOption.fold(0)(t => t.left + t.width) + 2, width)
    }

  /** The width of all the tracks. */
  private val TracksPx = Tracks.last.left + Tracks.last.width + 2

  /** The colour of what each speaker said. */
  private val You   = "rgb(5 150 105)"
  private val Agent = "rgb(113 113 122)"

  /** The least height of a band, so its decision and choices fit beside it, and of a row with something said in it. */
  private val BandMinPx = 58.0
  private val SaidMinPx = 46.0

  /** The track's bar, as a background layer. */
  private def bar(t: Track): String =
    val to = t.left + t.width
    s"linear-gradient(to right, transparent ${t.left}px, ${t.colour} ${t.left}px, ${t.colour} ${to}px, transparent ${to}px)"

  /** The card of something said: filled when the user said it, plain when the agent did. */
  private def saidStyle(byUser: Boolean): js.Object =
    js.Dynamic.literal(
      "borderLeft"      -> s"3px solid ${if byUser then You else Agent}",
      "backgroundColor" -> (if byUser then "rgb(5 150 105 / 0.22)" else "var(--card)")
    )

  /** How far the session's deciding is, as a bar and in words, with how much of what is left is in this area. */
  private def progressLine(p: Progress, here: Int): VdomNode =
    if p.left == 0 then
      <.span(
        ^.className := "rounded bg-green-100 px-1.5 py-0.5 font-semibold text-green-800",
        s"✓ All ${p.of} shared stretches of this session are decided"
      )
    else
      <.span(
        ^.className := "flex items-center gap-2",
        <.span(
          ^.className := "inline-block h-2 w-40 overflow-hidden rounded-full bg-muted",
          <.span(^.className := "block h-full bg-green-600", ^.style := js.Dynamic.literal("width" -> s"${100.0 * p.decided / p.of}%"))
        ),
        <.span(^.className := "font-semibold tabular-nums", s"${p.decided} of ${p.of} decided"),
        <.span(
          ^.className := "tabular-nums text-muted-foreground",
          s"in this session; ${p.left} left, ${Durations.short(p.leftMs)}" + (if here == 0 then ", none of them here" else s", $here of them here")
        )
      )

  /** What each look means, at the top. */
  private def key: VdomNode =
    def item(swatch: VdomNode, words: String) =
      <.span(^.key := words, ^.className := "flex items-center gap-1", swatch, words)
    def said(byUser: Boolean, words: String) =
      item(<.span(^.className := "inline-block h-3 w-5 rounded-sm border", ^.style := saidStyle(byUser)), words)
    <.div(
      ^.className := "space-y-1 text-[11px] text-muted-foreground",
      <.div(
        ^.className := "flex flex-wrap items-center gap-x-3 gap-y-1",
        <.span(^.className := "font-medium text-foreground", "Tracks"),
        <.span("a bar runs from start to end, each kind in its own track:"),
        Tracks.map(t =>
          item(<.span(^.className := "inline-block h-3", ^.style := js.Dynamic.literal("background" -> t.colour, "width" -> s"${t.width}px")), t.name)
        ).toVdomArray,
        item(
          <.span(
            ^.className := "inline-block h-3 w-1.5",
            ^.style     := js.Dynamic.literal("backgroundImage" -> s"repeating-linear-gradient(to bottom, $Grace 0 3px, transparent 3px 5px)")
          ),
          "broken: the bar carried on with no activity, counted through the 5-minute grace period"
        )
      ),
      <.div(
        ^.className := "flex flex-wrap items-center gap-x-3 gap-y-1",
        <.span(^.className := "font-medium text-foreground", "What was said"),
        <.span("pinned to its moment:"),
        said(true, "you"),
        said(false, "the agent")
      ),
      <.div(
        ^.className := "flex flex-wrap items-center gap-x-3 gap-y-1",
        <.span(^.className := "font-medium text-foreground", "Stretches"),
        <.span("run between the dark lines; click a thread's part of one to give it that stretch, again to take it back;"),
        item(<.span(^.className := "inline-block h-3 w-5 rounded-sm border", ^.style := js.Dynamic.literal("background" -> Has)), "has the stretch"),
        item(<.span(^.className := "inline-block h-3 w-5 rounded-sm border", ^.style := js.Dynamic.literal("backgroundImage" -> NotInIt)), "not part of the stretch")
      )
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
          .foreach(center)
      }

    private def center(band: dom.Element): Unit =
      band.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal("block" -> "center"))

    /** Scrolls the timeline to the stretch it was opened at. */
    def showOpened: Callback =
      $.props.map { p =>
        val bands = dom.document.querySelectorAll("[data-overlap-area] [data-stretch]")
        (0 until bands.length).map(bands(_)).find(_.getAttribute("data-stretch") == p.openAt).foreach(center)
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
      val attention = p.shared.flatMap(sh => StretchEvidence.around(p.signals, sh.threadIds.toSet, sh.start, sh.end))
        .distinctBy(_.id)
      val start     = (attention.map(_.start) ++ p.shared.map(_.start)).min
      val end       = (attention.map(_.end) ++ p.shared.map(_.end)).max
      val lanes     = p.shared.flatMap(_.threadIds).distinct
        // Columns in order of each thread's first signal in the area, so the eye runs left to right with time.
        .sortBy(t => attention.filter(_.threadId == t).map(_.start).minOption.getOrElse(Long.MaxValue))
      // The agents' turns in the area, cut to it, beside the user's own signals.
      val turns     = p.signals.filter(g => g.kind == SignalKind.Turn && lanes.contains(g.threadId) && g.start < end && g.end > start)
        .map(g => g.copy(start = math.max(g.start, start), end = math.min(g.end, end)))
      val evidence  = attention ++ turns
      val said      = p.said.filter(m => lanes.contains(m.threadId) && m.at >= start && m.at < end)
      val rows      = OverlapArea.rows(
        start,
        end,
        evidence.flatMap(g => Seq(g.start, g.end)) ++ p.shared.flatMap(sh => Seq(sh.start, sh.end)) ++ said.map(_.at)
      )
      // A row's height grows with its length; one with something said gets room for it, and each band's first row
      // grows so the band is tall enough for its decision and choices.
      val heights   =
        val base = rows.map((a, b) => OverlapArea.heightPx(b - a)).toArray
        rows.zipWithIndex.foreach { case ((a, b), i) =>
          if said.exists(m => m.at >= a && m.at < b) then base(i) = math.max(base(i), SaidMinPx)
        }
        p.shared.foreach { sh =>
          val in = rows.indices.filter(i => sh.start <= rows(i)._1 && rows(i)._2 <= sh.end)
          val h  = in.map(base).sum
          in.headOption.foreach(first => if h < BandMinPx then base(first) += BandMinPx - h)
        }
        base.toVector
      val toDecide  = p.shared.count(_.toDecide)
      def sharedAt(from: Long, to: Long): Option[Shared] = p.shared.find(sh => sh.start <= from && to <= sh.end)
      // A dark line where a stretch begins or ends, across the whole row.
      def edgeAt(from: Long): Boolean = p.shared.exists(sh => sh.start == from || sh.end == from)

      def cell(t: String, column: Int, row: Int, from: Long, to: Long): VdomNode =
        val covering  = evidence.filter(g => g.threadId == t && g.end > g.start && g.start < to && g.end > from)
        val bars      = Tracks.filter(k => covering.exists(_.kind == k.kind)).map(bar)
        // Present with no activity: counted only because the grace period joins two of its activities. The bar of the
        // activity before the gap carries on through it, dotted, in that activity's track.
        val grace     = Option.when(bars.isEmpty && p.present.exists((th, a, b) => th == t && a < to && b > from)) {
          val ofThread = evidence.filter(g => g.threadId == t && g.end > g.start)
          ofThread.filter(_.end <= from).maxByOption(_.end).orElse(ofThread.filter(_.start >= to).minByOption(_.start))
        }.flatten.flatMap(g => Tracks.find(_.kind == g.kind))
        val messages  = said.filter(m => m.threadId == t && m.at >= from && m.at < to)
        val band      = sharedAt(from, to)
        val member    = band.exists(_.threadIds.contains(t))
        // What a click on the thread's part of the stretch makes the decision: give the stretch to it, or take it back.
        val next      = band.map(sh => if sh.decision.contains(Allocation.WholeTo(t)) then None else Some(Allocation.WholeTo(t)))
        val clickable = member && !p.busy && band.zip(next).exists((sh, n) => sh.allows(n))
        val pointed   = clickable && band.exists(sh => s.pointing.contains(sh.id -> t))
        val has       = member && band.flatMap(_.decision).exists {
          case Allocation.WholeTo(x)   => x == t
          case Allocation.Portions(ms) => ms.get(t).exists(_ > 0)
          case Allocation.Nobody       => false
        }
        val layers    = bars ++ Option.when(band.nonEmpty && !member)(NotInIt)
        <.div(
          ^.key       := s"$t-$row",
          ^.className := "relative overflow-hidden border-l border-border py-0.5 pr-1 text-[10px] leading-tight" +
            (if clickable then " cursor-pointer" else ""),
          ^.style     := js.Dynamic.literal(
            "gridRow"         -> (row + 2),
            "gridColumn"      -> (column + 3),
            "paddingLeft"     -> s"${TracksPx + 6}px",
            "backgroundColor" -> (if pointed then "rgb(37 99 235 / 0.08)" else if has then Has else "transparent"),
            "backgroundImage" -> (if layers.isEmpty then "none" else layers.mkString(", ")),
            "borderTop"       -> (if edgeAt(from) then s"1px solid $Edge" else "")
          ),
          band.filter(_ => clickable).map(sh =>
            TagMod(
              ^.onMouseEnter --> $.modState(_.copy(pointing = Some(sh.id -> t))),
              ^.onMouseLeave --> $.modState(st => if st.pointing.contains(sh.id -> t) then st.copy(pointing = None) else st),
              ^.onClick --> (if sh.decision.contains(Allocation.WholeTo(t)) then p.undo(sh.id)
                             else p.decide(sh.id, Allocation.WholeTo(t)))
            )
          ).whenDefined,
          // Who has the stretch, once, at the top of that thread's part of it.
          band.filter(sh => has && !pointed && sh.start == from).map(sh =>
            <.div(
              ^.className := "mb-0.5 inline-block rounded bg-green-700 px-1 font-medium text-white",
              sh.decision match
                case Some(Allocation.Portions(ms)) => s"✓ has ${Durations.short(ms.getOrElse(t, 0L))} of it"
                case _                             => "✓ has this stretch"
            )
          ),
          // What a click does, once, at the top of the thread's part of the stretch under the pointer.
          band.filter(sh => pointed && sh.start == from).map(sh =>
            <.div(
              ^.className := "mb-0.5 inline-block rounded bg-blue-600 px-1 font-medium text-white",
              if sh.decision.contains(Allocation.WholeTo(t)) then s"Take it back from ${p.title(t)}" else s"Give to ${p.title(t)}"
            )
          ),
          grace.map(track =>
            <.div(
              ^.className := "pointer-events-none absolute top-0 bottom-0",
              // The same width and place as the bar it carries on, broken into dashes.
              ^.style     := js.Dynamic.literal(
                "left"            -> s"${track.left}px",
                "width"           -> s"${track.width}px",
                "backgroundImage" -> s"repeating-linear-gradient(to bottom, ${track.colour} 0 4px, transparent 4px 8px)"
              )
            )
          ),
          messages.map(m =>
            <.div(
              ^.key       := s"${m.at}",
              ^.className := "relative mb-0.5 line-clamp-3 break-words rounded-sm border border-border px-1" +
                (if m.byUser then " font-medium" else " text-muted-foreground"),
              ^.style     := saidStyle(m.byUser),
              // The tick from the tracks to the card marks the moment.
              <.span(
                ^.className := "absolute top-1 h-px",
                ^.style     := js.Dynamic.literal("left" -> s"-${8}px", "width" -> "6px", "background" -> (if m.byUser then You else Agent))
              ),
              <.span(^.className := "font-medium", if m.byUser then "You: " else "Agent: "),
              m.text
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
            progressLine(p.progress, toDecide),
            <.button(
              ^.`type`    := "button",
              ^.className := buttonClass,
              ^.onClick ==> nextToDecide,
              "Next to decide ↓"
            ).when(toDecide > 0),
            p.nextArea.filter(_ => toDecide == 0).map(next =>
              <.button(^.`type` := "button", ^.className := smallPrimaryButtonClass, ^.onClick --> next, "Next shared time →")
            ).whenDefined,
            <.button(
              ^.`type`    := "button",
              ^.className := buttonClass + " ml-auto",
              ^.onClick --> p.close,
              "Close (Esc)"
            )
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
              "gridTemplateColumns" -> s"11rem 5.5rem repeat(${lanes.length}, minmax(9rem, 1fr))",
              "gridTemplateRows"    -> ("auto" +: heights.map(h => s"${h}px")).mkString(" ")
            ),
            <.div(^.key := "corner", ^.className := "sticky top-0 z-10 border-b border-border bg-card", ^.style := js.Dynamic.literal("gridRow" -> 1, "gridColumn" -> 2)),
            lanes.zipWithIndex.map((t, i) =>
              <.button(
                ^.key       := s"head-$t",
                ^.`type`    := "button",
                ^.className := "sticky top-0 z-10 border-b border-l border-border bg-card px-1 py-1 text-left text-[11px] font-medium leading-tight hover:underline",
                ^.style     := js.Dynamic.literal("gridRow" -> 1, "gridColumn" -> (i + 3)),
                ^.onClick --> p.openThread(t),
                p.title(t)
              )
            ).toVdomArray,
            <.div(
              ^.key       := "decision-head",
              ^.className := "sticky top-0 z-10 border-b border-l border-border bg-card px-1 py-1 text-[11px] font-medium",
              ^.style     := js.Dynamic.literal("gridRow" -> 1, "gridColumn" -> 1),
              "Decision"
            ),
            rows.zipWithIndex.map { case ((from, _), i) =>
              <.div(
                ^.key       := s"time-$i",
                ^.className := "pr-1 text-right text-[10px] tabular-nums " +
                  (if p.shared.exists(_.start == from) then "font-medium" else "text-muted-foreground"),
                ^.style     := js.Dynamic.literal(
                  "gridRow"   -> (i + 2),
                  "gridColumn" -> 2,
                  "borderTop" -> (if edgeAt(from) then s"1px solid $Edge" else "")
                ),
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
                VdomAttr("data-stretch")   := sh.id,
                ^.className := "border-l border-border",
                ^.style     := js.Dynamic.literal(
                  "gridColumn"      -> 1,
                  "gridRow"         -> s"${first + 2} / span ${math.max(span, 1)}",
                  "backgroundColor" -> (if sh.toDecide then Undecided else "transparent"),
                  "borderLeft"      -> (if sh.toDecide then "3px solid rgb(225 29 72)" else ""),
                  "borderTop"       -> s"1px solid $Edge",
                  "borderBottom"    -> s"1px solid $Edge"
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
    .componentDidMount($ => $.backend.listen >> $.backend.showOpened)
    .componentWillUnmount(_.backend.unlisten)
    .build
