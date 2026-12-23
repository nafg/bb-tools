package billingapp

import billingcore.{BillingRpc, CivilDate, History, SubmissionRecord, Words}
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import org.scalajs.dom

import scala.scalajs.js

/** What was sent to Zoho or settled before, for a client or (`clientId` none) in threads that bill to nobody: for some
  * days or all, each with its undo, and what was sent as text to paste.
  */
object HistoryView:
  final case class Props(call: RpcCall, clientId: Option[String], openThread: String => Callback, events: js.Array[RealtimeEventJs])

  /** The days asked about, as typed; an empty end is open. */
  final case class Range(from: String, to: String)

  final case class State(
    range: Range = Range("", ""),
    /** What was read last, and the days it was read for. */
    read: Option[(Range, History)] = None,
    showAll: Boolean = false,
    undoing: Boolean = false,
    copied: Boolean = false,
    error: Option[String] = None)

  /** How many are shown until all are asked for. */
  private val Latest = 20

  final class Backend($ : BackendScope[Props, State]):
    def load: Callback =
      $.props.zip($.state).flatMap { (p, s) =>
        def end(typed: String) = Option.when(typed.nonEmpty)(CivilDate.parseOption(typed))
        (end(s.range.from), end(s.range.to)) match
          // Half typed.
          case (Some(None), _) | (_, Some(None)) => Callback.empty
          case (from, to)                        =>
            Callback.future(
              rpc(p.call, BillingRpc.History(p.clientId, from.flatten, to.flatten))
                .map(required(_, History.decode))
                // The days may have been changed while it was read.
                .map(h => $.modState(now => if now.range == s.range then now.copy(read = Some(s.range -> h), copied = false, error = None) else now))
                .recover { case e => $.modState(_.copy(error = Some(errorMessage(e)))) }
            )
      }

    private def ask(range: Range): Callback = $.modState(_.copy(range = range, showAll = false), load)

    private def undo(sub: SubmissionRecord): Callback =
      $.props.flatMap { p =>
        val asked =
          if sub.sentTo.isDefined then "Undo this send? Its Zoho entries are deleted, and its time is to be billed again."
          else "Undo this settle? Its time is to be billed again."
        ($.modState(_.copy(undoing = true, error = None)) >>
          Callback.future(
            rpc(p.call, BillingRpc.Undo(sub.id))
              .map(_ => $.modState(_.copy(undoing = false)) >> load)
              .recover { case e => $.modState(_.copy(undoing = false, error = Some(errorMessage(e)))) }
          )).when_(dom.window.confirm(s"${sub.rootTitle}\n\n$asked"))
      }

    private def copy(text: String): Callback =
      Callback.future(
        dom.window.navigator.clipboard.writeText(text).toFuture
          .map(_ => $.modState(_.copy(copied = true)))
          .recover { case e => $.modState(_.copy(error = Some(errorMessage(e)))) }
      )

    private def end(label: String, value: String, set: String => Range): VdomElement =
      <.label(
        ^.className := "flex items-center gap-1",
        label,
        <.input(
          ^.`type`    := "date",
          ^.className := inputClass + " text-xs",
          ^.value     := value,
          ^.onChange ==> ((e: ReactEventFromInput) => ask(set(e.target.value)))
        )
      )

    private def submission(p: Props, s: State, h: History, sub: SubmissionRecord): VdomElement =
      <.div(
        ^.key       := sub.id,
        ^.className := "flex items-baseline justify-between gap-3 border-t border-border/50 py-1",
        <.div(
          ^.className := "min-w-0 break-words",
          <.button(^.`type` := "button", ^.className := "text-left font-medium hover:underline", ^.onClick --> p.openThread(sub.rootThreadId), sub.rootTitle),
          <.span(^.className := "ml-2 text-muted-foreground", Words.submission(sub, ms => stamp(ms.toDouble, h.timeZone)))
        ),
        <.button(^.`type` := "button", ^.className := buttonClass + " shrink-0", ^.disabled := s.undoing, ^.onClick --> undo(sub), "Undo")
      )

    def render(p: Props, s: State): VdomElement =
      def month(label: String, monthsAgo: Int) =
        val now  = new js.Date()
        val on   = new js.Date(now.getFullYear().toInt, now.getMonth().toInt - monthsAgo, 1)
        val from = CivilDate(on.getFullYear().toInt, on.getMonth().toInt + 1, 1)
        val next = if from.month == 12 then CivilDate(from.year + 1, 1, 1) else from.copy(month = from.month + 1)
        <.button(^.`type` := "button", ^.className := buttonClass, ^.onClick --> ask(Range(from.iso, next.plusDays(-1).iso)), label)
      <.div(
        ^.className := "space-y-2 text-xs",
        <.div(
          ^.className := "flex flex-wrap items-center gap-2",
          <.span(^.className := "font-medium", if p.clientId.isEmpty then "Settled before" else "Sent and settled before"),
          end("from", s.range.from, v => s.range.copy(from = v)),
          end("to", s.range.to, v => s.range.copy(to = v)),
          month("This month", 0),
          month("Last month", 1),
          <.button(^.`type` := "button", ^.className := buttonClass, ^.onClick --> ask(Range("", "")), "All").when(s.range != Range("", ""))
        ),
        s.error.map(m => banner("error", m)),
        s.read.filter(_._1 == s.range).map(_._2) match
          case None    => <.div(^.className := "text-muted-foreground", if s.error.isEmpty then "Reading…" else "")
          case Some(h) =>
            <.div(
              ^.className := "space-y-2",
              <.div(^.className := "text-muted-foreground", "Nothing was sent or settled on these days.").when(h.submissions.isEmpty),
              Option.when(h.sentMinutes > 0)(<.div(
                ^.className := "flex flex-wrap items-center gap-2",
                s"${hoursMinutes(h.sentMinutes * 60_000.0)} sent",
                <.button(^.`type` := "button", ^.className := buttonClass, ^.onClick --> copy(h.report), if s.copied then "Copied" else "Copy as text for an email")
              )),
              Option.when(h.sentMinutes > 0)(<.details(
                <.summary(^.className := "cursor-pointer text-muted-foreground hover:text-foreground", "The text"),
                <.textarea(^.className := inputClass + " mt-1 h-40 w-full font-mono text-xs", ^.readOnly := true, ^.value := h.report)
              )),
              <.div((if s.showAll then h.submissions else h.submissions.take(Latest)).map(submission(p, s, h, _)).toVdomArray),
              <.button(
                ^.`type`    := "button",
                ^.className := buttonClass,
                ^.onClick --> $.modState(_.copy(showAll = true)),
                s"Show all ${h.submissions.size}"
              ).when(!s.showAll && h.submissions.size > Latest)
            )
      )

  val Component = ScalaComponent
    .builder[Props]("HistoryView")
    .initialState(State())
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(_.backend.load)
    .componentDidUpdate(x => x.backend.load.when_(changed(x.prevProps.events, x.currentProps.events)))
    .build
