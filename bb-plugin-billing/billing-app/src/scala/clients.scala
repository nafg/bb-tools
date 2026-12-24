package billingapp

import billingcore.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*

import scala.scalajs.js

/** The Clients tab: what is worked and not paid for. A row for each client keeps what is the user's to do (decide, send,
  * invoice) apart from what is on its way (time Zoho invoices by itself, unpaid invoices), and opens to the days, the
  * invoices and the past sends behind it. Time in threads nobody has chosen a client for is a row of its own.
  */
object ClientsView:
  /** `goTo` changes the page's address, given as the page's sub-path. */
  final case class Props(call: RpcCall, openThread: String => Callback, goTo: String => Callback, events: js.Array[RealtimeEventJs])

  /** What the tab shows, read together. */
  final case class Shown(outstanding: Outstanding, projects: Map[String, ProjectInfo], catalog: Either[String, CatalogResult])

  /** A row that can be opened. */
  enum Row:
    case Of(clientId: String)
    case NoClient

  final case class State(
    shown: Option[Shown] = None,
    loading: Boolean = false,
    /** Something changed since the last reading began. */
    stale: Boolean = false,
    error: Option[String] = None,
    opened: Set[Row] = Set.empty,
    /** What is being sent, while the confirmation is open. */
    sending: Option[Vector[EntriesDialog.Part]] = None,
    /** What was sent last from here, in a line. */
    outcome: Option[String] = None)

  /** Whether the event is of something this tab shows. */
  private def concerns(event: BillingEvent): Boolean =
    event match
      case BillingEvent.Changed(changes) => changes.exists { case Change.Summarized(_) | Change.NotesEdited(_) => false; case _ => true }
      case _                             => false

  /** Of recorded time, which is not rounded up to be billed yet. */
  private def rough(w: Worth): String     = Words.worth(w, Words.wholeDollars)
  private def exact(w: Worth): String     = Words.worth(w, exactly)
  private def exactly(cents: Long): String = Words.dollars(cents).stripSuffix(".00")

  private val linkClass  = "text-left underline decoration-dotted underline-offset-2 hover:text-foreground"
  private val quietClass = "mt-0.5 text-xs text-muted-foreground"

  private def link(onClick: Callback, content: TagMod*): VdomElement =
    <.button((^.`type` := "button") +: (^.className := linkClass) +: (^.onClick --> onClick) +: content*)

  private def button(style: String, onClick: Callback, content: TagMod*): VdomElement =
    <.button((^.`type` := "button") +: (^.className := style) +: (^.onClick --> onClick) +: content*)

  final class Backend($ : BackendScope[Props, State]):
    /** Reads everything again. What changes while it reads is read once it is done. */
    def load: Callback =
      $.props.zip($.state).flatMap { (p, s) =>
        if s.loading then $.modState(_.copy(stale = true))
        else
          $.modState(_.copy(loading = true, stale = false, error = None)) >>
            Callback.future(
              (for
                o <- rpc(p.call, BillingRpc.Outstanding).map(required(_, Outstanding.decode))
                m <- rpc(p.call, BillingRpc.ProjectMappings)
                c <- rpc(p.call, BillingRpc.Catalog(refresh = false)).map(Right(_)).recover { case e => Left(errorMessage(e)) }
              yield $.modState(_.copy(shown = Some(Shown(o, m.projects.toVector.map(pr => pr.projectId -> pr).toMap, c)))))
                .recover { case e => $.modState(_.copy(error = Some(errorMessage(e)))) }
                .map(_ >> $.modState(_.copy(loading = false), loadIfStale))
            )
      }

    // Not under an open confirmation: each entry sent from it is a change, and a reading asks Zoho for a lot.
    private def loadIfStale: Callback = $.state.flatMap(s => load.when_(s.stale && s.sending.isEmpty && !s.loading))

    def somethingChanged: Callback = $.modState(_.copy(stale = true), loadIfStale)

    private def toggle(row: Row): Callback =
      $.modState(s => s.copy(opened = if s.opened(row) then s.opened - row else s.opened + row))

    private def send(stretches: Vector[ReadyStretch]): Callback =
      $.modState(_.copy(
        sending = Some(stretches.groupBy(_.root).toVector.sortBy(_._2.map(_.day).min).map((root, its) =>
          EntriesDialog.Part(root, its.head.rootTitle, its.map(_.id))
        )),
        outcome = None
      ))

    private def toDay(p: Props, at: Long, words: String): VdomElement = link(p.goTo(s"sessions/$at"), words)

    /** What is the user's to do for a client, each with the way to do it. */
    private def yours(p: Props, o: Outstanding, c: Outstanding.OfClient): VdomElement =
      val row = Row.Of(c.client.id)
      <.div(
        ^.className := "space-y-1.5",
        Option.when(c.toDecide.nonEmpty)(<.div(
          button(
            buttonClass,
            p.goTo(s"sessions/${c.toDecide.keys.map(_.start).min}"),
            <.span(^.className := "font-medium", "Decide "),
            s"${Durations.short(c.toDecide.values.sum)} shared with other threads"
          ),
          <.div(^.className := quietClass, s"${Durations.short(c.waitingMs)} more can be sent after that").when(c.waitingMs > 0)
        )),
        Option.when(c.ready.ms > 0)(<.div(
          button(smallPrimaryButtonClass, send(c.unsent.flatMap(_._2.ready)), s"Send ${rough(c.ready)}"),
          c.readyInvoicedOn.flatMap(Words.sendBy(_, o.today)).map(by => <.div(^.className := quietClass, by))
        )),
        Option.when(c.toInvoice.all.nonEmpty)(<.div(
          button(
            buttonClass,
            toggle(row),
            ^.title := "Shows the time in Zoho that no invoice has yet. Make the invoice in Zoho.",
            <.span(^.className := "font-medium", "Invoice "),
            exact(c.toInvoice.worth)
          ),
          c.lastInvoiced.map(d => <.div(^.className := quietClass, s"Last invoice: ${Words.shortDay(d, o.today)}"))
        )),
        Option.when(c.drafts.nonEmpty)(
          button(
            buttonClass,
            toggle(row),
            <.span(^.className := "font-medium", s"Send ${counted(c.drafts.size, "draft invoice")} "),
            exactly(c.drafts.map(_.balanceCents).sum)
          )
        )
      )

    /** What will be paid, or asked for, without the user. */
    private def onItsWay(o: Outstanding, c: Outstanding.OfClient): VdomElement =
      val late = c.unpaid.filter(_.overdue(o.today))
      <.div(
        ^.className := "space-y-1.5",
        c.automatic.map((day, es) =>
          <.div(
            ^.key := day,
            <.div(^.className := "tabular-nums", exact(es.worth)),
            <.div(^.className := quietClass, Words.invoicedOn(day, o.today))
          )
        ).toVdomArray,
        Option.when(c.unpaid.nonEmpty)(<.div(
          <.div(^.className := "tabular-nums", s"${exactly(c.unpaidCents)} unpaid"),
          <.div(
            ^.className := quietClass,
            Words.unpaid(c.unpaid, o.today),
            <.span(^.className := "text-destructive", if late.size == c.unpaid.size then ", overdue" else s", ${late.size} overdue").when(late.nonEmpty)
          )
        ))
      )

    private def section(title: String, content: TagMod*): VdomElement =
      <.div((^.className := "space-y-1") +: <.div(^.className := "text-xs font-medium", title) +: content*)

    /** Time by the day it was worked, each day with what was done and what it comes to. */
    private def day(key: String, name: VdomNode, what: TagMod, amount: String, action: TagMod = EmptyVdom): VdomElement =
      <.div(
        ^.key       := key,
        ^.className := "flex items-baseline gap-3 border-t border-border/50 py-1 text-xs",
        <.div(^.className := "w-24 shrink-0", name),
        <.div(^.className := "min-w-0 flex-1 break-words text-muted-foreground", what),
        <.div(^.className := "shrink-0 text-right tabular-nums", amount),
        action
      )

    private def entries(o: Outstanding, es: Outstanding.Entries): TagMod =
      es.byDay.map((d, its) =>
        day(
          d,
          Words.shortDay(d, o.today),
          its.map(_.notes.trim).filter(_.nonEmpty).distinct.toList match
            case Nil           => "(no notes)"
            case only :: Nil   => only
            case first :: rest =>
              <.details(
                <.summary(^.className := "cursor-pointer hover:text-foreground", s"$first ", <.span(^.className := "whitespace-nowrap font-medium", s"and ${rest.size} more")),
                rest.zipWithIndex.map((notes, i) => <.div(^.key := i, ^.className := "mt-1", notes)).toVdomArray
              )
          ,
          exact(Worth.sum(its.map(_.worth)))
        )
      ).toVdomArray

    private def invoices(o: Outstanding, all: Vector[OpenInvoice]): TagMod =
      all.map(i =>
        day(
          i.number,
          <.a(^.className := linkClass, ^.href := i.url, ^.target := "_blank", ^.rel := "noopener noreferrer", i.number),
          <.span(
            ^.className := (if i.overdue(o.today) then "text-destructive" else ""),
            (i.project +: Vector(Words.invoice(i, o.today))).filter(_.nonEmpty).mkString(": ")
          ),
          exactly(i.balanceCents)
        )
      ).toVdomArray

    private def toSend(p: Props, o: Outstanding, c: Outstanding.OfClient): VdomElement =
      val byDay = c.unsent.flatMap((place, u) => u.ready.map(place -> _)).groupBy(_._2.day).toVector.sortBy(_._1)
      section(
        s"To send to Zoho: ${rough(c.ready)}",
        byDay.map((d, its) =>
          day(
            d,
            toDay(p, its.map(_._2.id.start).min, Words.shortDay(d, o.today)),
            its.map(_._2).distinctBy(_.root).map(s =>
              <.div(^.key := s.root, link(p.openThread(s.root), s.rootTitle))
            ).toVdomArray,
            rough(Worth.sum(its.map((place, s) => place.worth(s.ms)))),
            button(buttonClass, send(its.map(_._2)), "Send").when(byDay.size > 1)
          )
        ).toVdomArray
      )

    private def opened(p: Props, o: Outstanding, c: Outstanding.OfClient): VdomElement =
      <.div(
        ^.className := "space-y-4",
        Option.when(c.ready.ms > 0)(toSend(p, o, c)),
        Option.when(c.toInvoice.all.nonEmpty)(section(s"In Zoho, for you to invoice: ${exact(c.toInvoice.worth)}", entries(o, c.toInvoice))),
        Option.when(c.drafts.nonEmpty)(section("Draft invoices, not sent to the client", invoices(o, c.drafts))),
        Option.when(c.unpaid.nonEmpty)(section(s"Unpaid invoices: ${exactly(c.unpaidCents)}", invoices(o, c.unpaid))),
        c.automatic.map((d, es) =>
          <.div(^.key := d, section(s"In Zoho: ${exact(es.worth)}. ${Words.invoicedOn(d, o.today)}", entries(o, es)))
        ).toVdomArray,
        history(p, Some(c.client.id))
      )

    private def history(p: Props, clientId: Option[String]): VdomElement =
      HistoryView.Component(HistoryView.Props(p.call, clientId, p.openThread, p.events))

    private def row(s: State, which: Row, name: String, yours: TagMod, onItsWay: TagMod, body: => VdomElement): VdomElement =
      val isOpen = s.opened(which)
      <.div(
        ^.key       := which.toString,
        ^.className := "border-t border-border py-3",
        <.div(
          ^.className := "grid gap-x-4 gap-y-2 md:grid-cols-[minmax(0,1fr)_minmax(0,1.3fr)_minmax(0,1.3fr)]",
          <.div(button(
            "text-left text-sm font-medium hover:underline",
            toggle(which),
            ^.aria.expanded := isOpen,
            <.span(^.className := "mr-1.5 inline-block w-3 text-muted-foreground", if isOpen then "▾" else "▸"),
            name
          )),
          <.div(^.className := "text-sm", yours),
          <.div(^.className := "text-sm", onItsWay)
        ),
        <.div(^.className := "mt-3 md:pl-5", body).when(isOpen)
      )

    /** The threads of one bb project that nobody has chosen a client for. One that bills to no Zoho project yet is asked
      * about whole: its threads have none to choose.
      */
    private def unchosenIn(p: Props, o: Outstanding, shown: Shown, threads: Vector[UnchosenThread]): VdomElement =
      val account = threads.head.account
      val project = shown.projects.get(account.projectId)
      <.div(
        ^.key       := account.projectId,
        ^.className := "space-y-2",
        <.div(
          ^.className := "text-xs",
          <.span(^.className := "font-medium", if account.projectName.isEmpty then "Threads whose bb project is unknown" else account.projectName),
          s": ${Durations.short(Outstanding.msOf(threads))}"
        ),
        project.filter(_.zoho.isEmpty).map(pr =>
          ProjectBillTo.Component(ProjectBillTo.Props(p.call, pr, shown.catalog.map(_.projects.toVector), load))
        ),
        threads.map(t =>
          <.div(
            ^.key       := t.account.threadId,
            ^.className := "grid gap-x-3 gap-y-1 border-t border-border/50 py-1 text-xs md:grid-cols-[6rem_minmax(0,1fr)_5rem_minmax(0,1fr)]",
            <.div(toDay(p, t.since.at, Words.shortDay(t.since.day, o.today))),
            <.div(
              link(p.openThread(t.account.threadId), t.account.title),
              <.span(^.className := "text-muted-foreground", s" and ${counted(t.under, "thread")} under it").when(t.under > 0)
            ),
            <.div(^.className := "tabular-nums md:text-right", Durations.short(t.ms)),
            BillToSelect.Component(BillToSelect.forAccount(t.account, project, p.call, load).copy(note = None))
          )
        ).toVdomArray
      )

    private def noClient(p: Props, s: State, shown: Shown): VdomElement =
      val o       = shown.outstanding
      val oldest  = o.unchosen.map(_.since).minByOption(_.at)
      row(
        s,
        Row.NoClient,
        "No client chosen",
        TagMod(
          Option.when(o.unchosen.nonEmpty)(<.div(
            button(buttonClass, toggle(Row.NoClient), <.span(^.className := "font-medium", "Choose "), s"where ${Durations.short(o.unchosenMs)} bills"),
            oldest.map(m => <.div(^.className := quietClass, s"Since ${Words.shortDay(m.day, o.today)}"))
          ))
        ),
        EmptyVdom,
        <.div(
          ^.className := "space-y-4",
          o.unchosen.groupBy(_.account.projectId).values.toVector.sortBy(ts => -Outstanding.msOf(ts)).map(unchosenIn(p, o, shown, _)).toVdomArray,
          Option.when(o.past(None))(history(p, None))
        )
      )

    private def folded(summary: String, content: TagMod): VdomElement =
      <.details(
        ^.className := "border-t border-border py-3 text-sm",
        <.summary(^.className := "cursor-pointer text-muted-foreground hover:text-foreground", summary),
        <.div(^.className := "mt-2 space-y-4 md:pl-5", content)
      )

    /** What is over a year old, by client. */
    private def old(o: Outstanding): VdomElement =
      val entriesOf  = o.old.entries.groupBy(_.place.client.id)
      val invoicesOf = o.old.invoices.groupBy(i => (i.client.id, i.draft)).withDefaultValue(Vector.empty)
      val unpaid     = o.old.invoices.filterNot(_.draft)
      val drafts     = o.old.invoices.filter(_.draft)
      val totals     = Vector(
        Option.when(o.old.entries.nonEmpty)(s"${exact(Worth.sum(o.old.entries.map(_.worth)))} never invoiced"),
        Option.when(unpaid.nonEmpty)(s"${exactly(unpaid.map(_.balanceCents).sum)} invoiced and not paid"),
        Option.when(drafts.nonEmpty)(s"${exactly(drafts.map(_.balanceCents).sum)} in ${counted(drafts.size, "draft invoice")}")
      ).flatten
      def invoiced(c: Client, draft: Boolean, title: String) =
        val is = invoicesOf((c.id, draft)).sortBy(_.day)
        Option.when(is.nonEmpty)(section(s"$title: ${exactly(is.map(_.balanceCents).sum)}", invoices(o, is)))
      folded(
        s"Over a year old: ${totals.mkString(", ")}",
        (o.old.entries.map(_.place.client) ++ o.old.invoices.map(_.client)).distinctBy(_.id).sortBy(_.name).map { c =>
          <.div(
            ^.key       := c.id,
            ^.className := "space-y-2",
            <.div(^.className := "font-medium", c.name),
            entriesOf.get(c.id).map(Outstanding.Entries(_)).map(es => section(s"In Zoho, never invoiced: ${exact(es.worth)}", entries(o, es))),
            invoiced(c, draft = false, "Invoiced, not paid"),
            invoiced(c, draft = true, "Draft invoices, never sent")
          )
        }.toVdomArray
      )

    private def total(label: String, value: String): VdomElement =
      <.div(<.div(^.className := quietClass, label), <.div(^.className := "text-base font-semibold tabular-nums", value))

    private def view(p: Props, s: State, shown: Shown): VdomElement =
      val o                                  = shown.outstanding
      def ofZoho(value: String): String      = if o.zoho.isLeft then "not known" else value
      val rows: Vector[(Long, VdomElement)] =
        o.clients.map(c =>
          c.yoursMs -> row(
            s,
            Row.Of(c.client.id),
            c.client.name,
            yours(p, o, c),
            onItsWay(o, c),
            opened(p, o, c)
          )
        ) ++ Option.when(o.unchosen.nonEmpty || o.past(None))(o.unchosenMs -> noClient(p, s, shown))
      <.div(
        ^.className := "space-y-4",
        o.zoho.left.toOption.map(e => banner("warn", s"Zoho could not be read, so what is there is not known, and hours have no dollars: $e")),
        <.div(
          ^.className := "flex flex-wrap gap-x-8 gap-y-2",
          total("To send", rough(o.toSend)),
          total("In Zoho, for you to invoice", ofZoho(exact(o.toInvoice))),
          total("Invoiced, waiting to be paid", ofZoho(exactly(o.unpaidCents)))
        ),
        <.div(
          <.div(
            ^.className := s"hidden gap-x-4 pb-1.5 md:grid md:grid-cols-[minmax(0,1fr)_minmax(0,1.3fr)_minmax(0,1.3fr)] $quietClass",
            <.div("Client"),
            <.div("Yours to do"),
            <.div("On its way")
          ),
          rows.sortBy(-_._1).map(_._2).toVdomArray,
          Option.when(o.old.entries.nonEmpty || o.old.invoices.nonEmpty)(old(o)),
          Option.when(o.others.nonEmpty)(folded(
            s"Other clients: ${o.others.map(_.name).mkString(", ")}",
            o.others.map(c => row(s, Row.Of(c.id), c.name, EmptyVdom, EmptyVdom, history(p, Some(c.id)))).toVdomArray
          ))
        )
      )

    def render(p: Props, s: State): VdomElement =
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
        s.outcome.map(m => banner("info", m)),
        s.shown.map(view(p, s, _)),
        s.sending.map(parts =>
          EntriesDialog.Component(EntriesDialog.Props(
            p.call,
            parts,
            s.shown.fold("UTC")(_.outstanding.timeZone),
            (made, stretches) => $.modState(_.copy(outcome = Some(EntriesDialog.outcome(made, stretches)), stale = true)),
            $.modState(_.copy(sending = None), loadIfStale)
          ))
        )
      )

  val Component = ScalaComponent
    .builder[Props]("ClientsView")
    .initialState(State())
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(_.backend.load)
    .componentDidUpdate(x => x.backend.somethingChanged.when_(arrived(x.prevProps.events, x.currentProps.events).exists(concerns)))
    .build

/** Where all the threads of a bb project that bills to no Zoho project yet belong: one of them, or not client work. */
object ProjectBillTo:
  final case class Props(call: RpcCall, project: ProjectInfo, zohoProjects: Either[String, Vector[CatalogProject]], reload: Callback)
  final case class State(busy: Boolean, error: Option[String])

  final class Backend($ : BackendScope[Props, State]):
    private def choose(e: ReactEventFromInput): Callback =
      val value = e.target.value
      $.props.flatMap { p =>
        val request = value.split('|') match
          case Array(projectId, taskId) => BillingRpc.SetProjectMapping(p.project.projectId, Vector(ProjectZoho(projectId, taskId)))
          case _                        => BillingRpc.SetProjectNotClientWork(p.project.projectId, notClientWork = true)
        ($.modState(_.copy(busy = true, error = None)) >>
          Callback.future(
            rpc(p.call, request)
              .map(_ => $.modState(_.copy(busy = false)) >> p.reload)
              .recover { case err => $.modState(_.copy(busy = false, error = Some(errorMessage(err)))) }
          )).when_(value.nonEmpty)
      }

    def render(p: Props, s: State): VdomElement =
      <.div(
        ^.className := "text-xs",
        <.label(
          ^.className := "flex flex-wrap items-center gap-2",
          <.span(s"All of ${p.project.name}'s threads bill to"),
          <.select(
            ^.className := inputClass + " max-w-full",
            ^.value     := "",
            ^.disabled  := s.busy,
            ^.onChange ==> choose,
            <.option(^.value := "", "choose…"),
            <.option(^.value := BillTo.Unbillable, "Not client work"),
            p.zohoProjects.getOrElse(Vector.empty).groupBy(_.customerName).toVector.sortBy(_._1).map((customer, projects) =>
              <.optgroup(
                ^.key             := customer,
                VdomAttr("label") := customer,
                (for pr <- projects; t <- pr.tasks.toVector yield BillTo.value(pr.projectId, t.taskId) -> s"${pr.projectName} / ${t.taskName}")
                  .map((v, label) => <.option(^.key := v, ^.value := v, label)).toVdomArray
              )
            ).toVdomArray
          )
        ),
        p.zohoProjects.left.toOption.map(m => <.div(^.className := "text-destructive", s"Zoho's projects could not be read, so there are none to choose: $m")),
        s.error.map(m => <.div(^.className := "text-destructive", m))
      )

  val Component = ScalaComponent
    .builder[Props]("ProjectBillTo")
    .initialState(State(busy = false, error = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .build
