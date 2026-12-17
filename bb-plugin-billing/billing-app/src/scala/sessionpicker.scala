package billingapp

import billingcore.{CivilDate, Durations}
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*

/** A button that opens a month calendar of every recorded session: each day says how much it has left to bill, and a
  * click on a day lists its sessions to open one. Closed, it takes the room of one button.
  */
object SessionPicker:
  /** `sessions` oldest first; `current` the index of the open one; `go` opens a session by index. */
  final case class Props(
    sessions: Vector[SessionRefJs],
    timeZone: String,
    current: Int,
    go: Int => Callback,
    disabled: Boolean)

  /** `month` is the first day of the month shown; `day` the day whose sessions are listed. */
  enum State:
    case Closed
    case Open(month: CivilDate, day: CivilDate)

  private val MonthNames = Vector(
    "January", "February", "March", "April", "May", "June",
    "July", "August", "September", "October", "November", "December"
  )

  private def firstOfMonth(d: CivilDate): CivilDate = d.copy(day = 1)

  private def nextMonth(d: CivilDate): CivilDate =
    if d.month == 12 then CivilDate(d.year + 1, 1, 1) else CivilDate(d.year, d.month + 1, 1)

  private def previousMonth(d: CivilDate): CivilDate =
    if d.month == 1 then CivilDate(d.year - 1, 12, 1) else CivilDate(d.year, d.month - 1, 1)

  final class Backend($ : BackendScope[Props, State]):
    def render(p: Props, s: State): VdomElement =
      // Each session belongs to the day it starts on.
      val byDay = p.sessions.zipWithIndex.groupBy((ss, _) => CivilDate.parse(localDay(ss.start, p.timeZone)))
      def dayOf(i: Int) = CivilDate.parse(localDay(p.sessions(i).start, p.timeZone))
      val toggle        = <.button(
        ^.`type`    := "button",
        ^.className := buttonClass,
        ^.disabled  := p.disabled,
        ^.onClick --> $.modState {
          case State.Closed => State.Open(firstOfMonth(dayOf(p.current)), dayOf(p.current))
          case _            => State.Closed
        },
        "Go to a day…"
      )
      s match
        case State.Closed            => <.div(^.className := "relative", toggle)
        case State.Open(month, day) =>
          val first   = firstOfMonth(dayOf(0))
          val last    = firstOfMonth(dayOf(p.sessions.length - 1))
          val days    = Iterator.iterate(month)(_.plusDays(1)).takeWhile(_.month == month.month).toVector
          val blanks  = month.dayOfWeek
          def monthButton(label: String, to: CivilDate, enabled: Boolean) =
            <.button(
              ^.`type`    := "button",
              ^.className := "rounded px-2 hover:bg-accent disabled:opacity-30",
              ^.disabled  := !enabled,
              ^.onClick --> $.setState(State.Open(to, day)),
              label
            )
          def cell(d: CivilDate) =
            val sessions = byDay.getOrElse(d, Vector.empty)
            val left     = sessions.map(_._1.unbilledMs).sum
            val isOpen   = sessions.exists(_._2 == p.current)
            <.button(
              ^.key       := d.iso,
              ^.`type`    := "button",
              ^.disabled  := sessions.isEmpty,
              ^.title     := (if sessions.isEmpty then "Nothing recorded"
                              else if left > 0 then s"${Durations.short(left.toLong)} left to bill"
                              else "Nothing left to bill"),
              ^.className := "flex h-11 flex-col items-center justify-start rounded border pt-0.5 text-[11px] leading-tight " +
                (if d == day then "border-primary ring-1 ring-primary " else "border-transparent ") +
                (if isOpen then "bg-accent " else "") +
                (if sessions.isEmpty then "text-muted-foreground/40" else "hover:bg-accent"),
              ^.onClick --> $.setState(State.Open(month, d)),
              <.span(d.day),
              (if left > 0 then <.span(^.className := "font-semibold", Durations.short(left.toLong))
               else <.span(^.className := "text-muted-foreground", "✓")).when(sessions.nonEmpty)
            )
          val listed  = byDay.getOrElse(day, Vector.empty)
          <.div(
            ^.className := "relative",
            toggle,
            <.div(
              ^.className := "absolute left-0 top-full z-[65] mt-1 w-[22rem] space-y-2 rounded-md border border-border bg-background p-2 text-xs shadow-lg",
              <.div(
                ^.className := "flex items-center justify-between",
                monthButton("‹", previousMonth(month), month.epochDay > first.epochDay),
                <.span(^.className := "font-medium", s"${MonthNames(month.month - 1)} ${month.year}"),
                monthButton("›", nextMonth(month), month.epochDay < last.epochDay)
              ),
              <.div(
                ^.className := "grid grid-cols-7 gap-0.5 text-center",
                Vector("S", "M", "T", "W", "T", "F", "S").zipWithIndex.map((w, i) =>
                  <.span(^.key := s"w$i", ^.className := "text-[10px] text-muted-foreground", w)
                ).toVdomArray,
                (0 until blanks).map(i => <.span(^.key := s"b$i")).toVdomArray,
                days.map(cell).toVdomArray
              ),
              <.div(
                ^.className := "space-y-1 border-t border-border pt-2",
                if listed.isEmpty then <.div(^.className := "text-muted-foreground", "Nothing recorded that day.")
                else
                  listed.map { (ss, i) =>
                    <.button(
                      ^.key       := ss.start,
                      ^.`type`    := "button",
                      ^.className := "flex w-full justify-between gap-2 rounded px-1 py-0.5 text-left hover:bg-accent " +
                        (if i == p.current then "bg-accent font-medium" else ""),
                      ^.onClick --> ($.setState(State.Closed) >> p.go(i)),
                      <.span(s"${clock(ss.start, p.timeZone)} to ${clock(ss.end, p.timeZone)} · ${ss.threads} threads"),
                      <.span(
                        ^.className := (if ss.unbilledMs > 0 then "font-semibold" else "text-muted-foreground"),
                        if ss.unbilledMs > 0 then s"${Durations.short(ss.unbilledMs.toLong)} to bill" else "nothing to bill"
                      )
                    )
                  }.toVdomArray
              )
            )
          )

  val Component = ScalaComponent
    .builder[Props]("SessionPicker")
    .initialState[State](State.Closed)
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .build
