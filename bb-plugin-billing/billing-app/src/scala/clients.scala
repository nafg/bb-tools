package billingapp

import billingcore.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*

/** The Clients tab: what is worked and not paid for, per client and Zoho project, in the order it becomes money: shared
  * time to decide, time to send, time in Zoho on no invoice, unpaid invoices.
  */
object ClientsView:
  /** `goTo` changes the page's address, given as the page's sub-path. */
  final case class Props(call: RpcCall, goTo: String => Callback)
  final case class State(outstanding: Option[Outstanding], loading: Boolean, error: Option[String])

  private val cell = "px-2 py-2 text-right align-top"

  final class Backend($ : BackendScope[Props, State]):
    def load: Callback =
      $.props.flatMap { p =>
        $.modState(_.copy(loading = true, error = None)) >>
          Callback.future(
            rpc(p.call, BillingRpc.Outstanding)
              .map(r => required(r, Outstanding.decode))
              .map(o => $.modState(_.copy(outstanding = Some(o), loading = false)))
              .recover { case e => $.modState(_.copy(loading = false, error = Some(errorMessage(e)))) }
          )
      }

    private def amount(value: String, notes: TagMod*): VdomElement =
      <.td(^.className := cell, <.div(^.className := "font-medium tabular-nums", value), <.div(^.className := "text-xs text-muted-foreground", notes.toTagMod))

    private val nothing: VdomElement = <.td(^.className := cell + " text-muted-foreground", "–")

    /** The day of the oldest work of an amount, opening the session it is in. */
    private def since(p: Props, o: Outstanding, oldest: Option[Moment]): TagMod =
      oldest.whenDefined(s =>
        <.button(
          ^.`type`    := "button",
          ^.className := "underline decoration-dotted underline-offset-2 hover:text-foreground",
          ^.onClick --> p.goTo(s"sessions/${s.at}"),
          s"since ${Words.shortDay(s.day, o.today)}"
        )
      )

    private def stages(p: Props, o: Outstanding, unsent: Unsent, zoho: Either[String, ZohoOpen]): TagMod =
      TagMod(
        if unsent.toDecideMs == 0 then nothing else amount(Durations.short(unsent.toDecideMs), since(p, o, unsent.toDecideSince)),
        if unsent.readyMs == 0 then nothing else amount(Durations.short(unsent.readyMs), since(p, o, unsent.readySince)),
        zoho match
          case Left(_)  => TagMod(amount("?"), amount("?"))
          case Right(z) =>
            TagMod(
              if z.entries.isEmpty then nothing
              else amount(hoursMinutes(z.minutes * 60_000), s"since ${Words.shortDay(z.entries.map(_.day).min, o.today)}"),
              if z.invoices.isEmpty then nothing
              else
                val late = z.awaited.filter(_.overdue(o.today))
                amount(
                  Words.dollars(z.awaitedCents),
                  <.div(s"${z.awaited.size} ${if z.awaited.size == 1 then "invoice" else "invoices"}").when(z.awaited.nonEmpty),
                  <.div(
                    ^.className := "text-destructive",
                    s"${if late.size == z.awaited.size then "" else s"${late.size} "}overdue since ${late.map(_.dueDay).minOption.fold("")(Words.shortDay(_, o.today))}"
                  ).when(late.nonEmpty),
                  z.drafts.toTagMod(i => <.div(s"+ ${Words.dollars(i.balanceCents)} draft, not sent"))
                )
            )
      )

    private def client(p: Props, o: Outstanding, c: Outstanding.Client): TagMod =
      def name(p: Outstanding.Project) = if p.name.isEmpty then "Not for a project" else p.name
      val nameCell                     = "py-2 pr-2 text-left align-top"
      c.projects match
        case Vector(only) =>
          <.tr(
            ^.key       := c.name,
            ^.className := "border-t border-border",
            <.td(^.className := nameCell, <.div(^.className := "font-medium", c.name), <.div(^.className := "text-xs text-muted-foreground", name(only))),
            stages(p, o, only.unsent, only.zoho)
          )
        case several      =>
          val all = several.map(_.zoho).collect { case Right(z) => z }
          (<.tr(
            ^.key       := c.name,
            ^.className := "border-t border-border",
            <.td(^.className := nameCell + " font-medium", c.name),
            stages(
              p,
              o,
              several.map(_.unsent).foldLeft(Unsent.none)(_ + _),
              o.zoho.map(_ => ZohoOpen(all.flatMap(_.entries), all.flatMap(_.invoices)))
            )
          ) +: several.map(each =>
            <.tr(
              ^.key := s"${c.name}/${each.name}",
              <.td(^.className := nameCell + " pl-4 text-xs text-muted-foreground", name(each)),
              stages(p, o, each.unsent, each.zoho)
            )
          )).toTagMod

    def render(p: Props, s: State): VdomElement =
      val head = "px-2 py-1.5 text-right align-bottom font-normal"
      <.div(
        ^.className := "space-y-4",
        <.div(
          ^.className := "flex items-center gap-3",
          <.div(^.className := "text-sm font-medium", "Worked and not paid for"),
          <.button(
            ^.`type`    := "button",
            ^.className := buttonClass,
            ^.disabled  := s.loading,
            ^.onClick --> load,
            if s.loading then "Reading…" else "Read again"
          )
        ),
        s.error.map(m => banner("error", m)),
        s.outstanding.map { o =>
          <.div(
            ^.className := "space-y-6",
            o.zoho.left.toOption.map(e => banner("warn", s"Zoho could not be read, so what is there is not known: $e")),
            <.div(
              ^.className := "overflow-x-auto",
              <.table(
                ^.className := "w-full text-sm",
                <.thead(
                  ^.className := "text-xs text-muted-foreground",
                  <.tr(
                    <.th(^.className := "py-1.5 text-left align-bottom font-normal", "Client"),
                    <.th(^.className := head, "Shared time to decide"),
                    <.th(^.className := head, "Ready to send"),
                    <.th(^.className := head, "In Zoho, not invoiced"),
                    <.th(^.className := head, "Invoiced, not paid")
                  )
                ),
                <.tbody(
                  o.clients.toTagMod(client(p, o, _)),
                  <.tr(
                    ^.className := "border-t-2 border-border",
                    <.td(^.className := "py-2 pr-2 align-top font-medium", "All clients"),
                    stages(p, o, o.unsentTotal, o.zoho)
                  )
                )
              )
            ),
            <.div(
              ^.className := "space-y-2",
              <.div(^.className := "text-sm font-medium", s"No client chosen: ${Durations.short(o.noClientTotal.readyMs + o.noClientTotal.toDecideMs)}"),
              <.div(
                ^.className     := "text-xs text-muted-foreground",
                "Time in threads nobody has said are client work or not. Choose for a whole bb project under ",
                <.button(^.`type` := "button", ^.className := "underline underline-offset-2 hover:text-foreground", ^.onClick --> p.goTo("projects"), "Projects"),
                ", or for one thread in its Billing panel."
              ),
              <.table(
                ^.className := "text-sm",
                <.tbody(o.noClient.sortBy(-_._2.readyMs).toTagMod((name, u) =>
                  <.tr(
                    ^.key := name,
                    <.td(^.className := "py-1 pr-6", name),
                    <.td(^.className := "py-1 pr-3 text-right font-medium tabular-nums", Durations.short(u.readyMs + u.toDecideMs)),
                    <.td(^.className := "py-1 text-xs text-muted-foreground", since(p, o, u.since))
                  )
                ))
              )
            ).when(o.noClient.nonEmpty)
          )
        }
      )

  val Component = ScalaComponent
    .builder[Props]("ClientsView")
    .initialState(State(outstanding = None, loading = false, error = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(_.backend.load)
    .build
