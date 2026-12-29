package agentmailapp

import agentmailcore.EmailAddress
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*

import scala.scalajs.js
import scala.scalajs.js.annotation.JSExportTopLevel

private val outlineButton =
  "shrink-0 rounded-md border border-border px-2.5 py-1 text-xs hover:bg-accent disabled:opacity-50"

/** One email thread, to handle in place: its conversation, and the replies drafted in it. */
object EmailThreadDetail:
  final case class Props(emailThreadId: String, item: Option[InboxEmail], page: EmailPageProps)

  final case class State(thread: Option[EmailThreadResult], error: Option[String])

  final class Backend($ : BackendScope[Props, State]):
    def load: Callback =
      $.props.flatMap { props =>
        Callback.future(
          props.page
            .call("emailThread", js.Dynamic.literal("emailThreadId" -> props.emailThreadId))
            .toFuture
            .map(result => $.setState(State(Some(result.asInstanceOf[EmailThreadResult]), None)))
            .recover { case e => $.modState(_.copy(error = Some(errorMessage(e)))) }
        )
      }

    private def act(method: String, input: js.Any, andThen: Callback): Callback =
      $.props.flatMap { props =>
        Callback.future(
          props.page
            .call(method, input)
            .toFuture
            .map(_ => andThen)
            .recover { case e => $.modState(_.copy(error = Some(errorMessage(e)))) }
        )
      }

    def render(props: Props, s: State): VdomElement =
      val messages = s.thread.toVector.flatMap(_.conversation.messages)
      val subject  = props.item.map(_.subject).filter(_.nonEmpty)
      <.div(
        ^.className := "space-y-3",
        <.div(
          ^.className := "flex flex-wrap items-center gap-2",
          <.button(
            ^.`type`    := "button",
            ^.className := (outlineButton + " @3xl:hidden"),
            ^.onClick --> Callback(props.page.select("")),
            "← All email"
          ),
          <.h2(^.className := "min-w-0 flex-1 truncate text-base font-medium", subject.getOrElse("Email")),
          props.item.flatMap(item => Option(item.owner)).map(owner =>
            <.button(
              ^.`type`    := "button",
              ^.className := outlineButton,
              ^.onClick --> Callback(props.page.openThread(owner.threadId)),
              "Open thread"
            )
          ),
          props.item.map { item =>
            if item.archivedBy == null then
              <.button(
                ^.`type`    := "button",
                ^.className := outlineButton,
                ^.onClick --> act(
                  "archive",
                  js.Dynamic.literal("emailThreadId" -> item.emailThreadId, "messageId" -> item.messageId),
                  Callback(props.page.select(""))
                ),
                "Archive"
              )
            else EmptyVdom
          },
          props.item.map { item =>
            if item.archivedBy != null || item.snoozedUntil != null then
              <.button(
                ^.`type`    := "button",
                ^.className := outlineButton,
                ^.onClick --> act("toInbox", js.Dynamic.literal("emailThreadId" -> item.emailThreadId), Callback.empty),
                "Move to inbox"
              )
            else EmptyVdom
          }
        ),
        props.item.flatMap(EmailPage.standing).map(text => <.div(^.className := "text-sm text-muted-foreground", text)),
        props.item.flatMap(EmailPage.ownerName).map(name =>
          <.div(^.className := "text-xs text-muted-foreground", s"Thread: $name")
        ),
        s.error.map(message => <.div(^.className := "text-sm text-destructive", message)),
        <.div(^.className := "text-sm text-muted-foreground", "Loading…").when(s.thread.isEmpty && s.error.isEmpty),
        s.thread.map(thread =>
          <.div(
            ^.className := "rounded-lg border border-border bg-card px-4 py-2",
            // A new message remakes the view, which opens the newest message.
            ConversationView.Component.withKey(messages.lastOption.fold("")(_.messageId))(
              ConversationView.Props(thread.conversation, None)
            )
          )
        ),
        s.thread.toVector
          .flatMap(_.drafts)
          .map(d => DraftCard.Component.withKey(d.draftId)(DraftCard.Props(d, props.page.call, load)): VdomNode)
          .toVdomArray
      )

  val Component = ScalaComponent
    .builder[Props]("EmailThreadDetail")
    .initialState(State(thread = None, error = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(_.backend.load)
    .componentDidUpdate(x =>
      if x.prevProps.page.signal != x.currentProps.page.signal then x.backend.load else Callback.empty
    )
    .build

/** The user's email: the inbox, drafts nobody sent, what is snoozed and what was archived. Picking an email thread shows it beside the list, or instead of it where there is no room.
  */
object EmailPage:
  final case class State(lists: Option[InboxResult], error: Option[String])

  private def time(unixSeconds: Double): String = shortTime(new js.Date(unixSeconds * 1000).toISOString())

  /** What was noted about where the email thread is, for the user; None when nothing was. */
  def standing(item: InboxEmail): Option[String] =
    val note  = Option(item.note).filter(_.nonEmpty)
    val until = item.snoozedUntil.asInstanceOf[Any]
    if until != null then Some(s"Snoozed until ${time(until.asInstanceOf[Double])}${note.fold("")(": " + _)}")
    else
      item.archivedBy match
        case null    => note.map("Agent: " + _)
        case "reply" => Some("You replied")
        case "user"  => Some("You archived it")
        case _       => Some(s"Agent: ${note.getOrElse("archived it")}")

  def ownerName(item: InboxEmail): Option[String] =
    Option(item.owner).map(owner =>
      Option(owner.title).getOrElse("Untitled thread") + (if owner.archived then " (archived)" else "")
    )

  final class Backend($ : BackendScope[EmailPageProps, State]):
    def load: Callback =
      $.props.flatMap { props =>
        Callback.future(
          props
            .call("inbox", js.Dynamic.literal())
            .toFuture
            .map(result => $.setState(State(Some(result.asInstanceOf[InboxResult]), None)))
            .recover { case e => $.modState(_.copy(error = Some(errorMessage(e)))) }
        )
      }

    private def row(props: EmailPageProps, item: InboxEmail): VdomNode =
      <.button(
        ^.key       := item.emailThreadId,
        ^.`type`    := "button",
        ^.className := ("block w-full space-y-0.5 px-3 py-2 text-left text-sm hover:bg-accent/50" +
          (if props.selected == item.emailThreadId then " bg-accent" else "")),
        ^.onClick --> Callback(props.select(item.emailThreadId)),
        <.span(
          ^.className := "flex items-baseline justify-between gap-2",
          <.span(^.className := "min-w-0 truncate font-medium", EmailAddress.label(item.sender)),
          <.span(
            ^.className := ("shrink-0 text-xs " +
              (if item.urgent && item.archivedBy == null && item.snoozedUntil == null then "font-medium text-destructive"
               else "text-muted-foreground")),
            time(item.receivedAt)
          )
        ),
        <.span(^.className := "block truncate", if item.subject.nonEmpty then item.subject else "(no subject)"),
        <.span(^.className := "block truncate text-xs text-muted-foreground", item.snippet),
        standing(item).map(text => <.span(^.className := "block truncate text-xs", text)),
        <.span(^.className := "block text-xs font-medium text-primary", "Reply drafted, not sent")
          .when(item.hasDraft && item.archivedBy == null),
        ownerName(item).map(name => <.span(^.className := "block truncate text-xs text-muted-foreground", s"Thread: $name"))
      )

    private def section(title: String)(content: VdomNode): VdomElement =
      <.section(
        ^.className := "space-y-1.5",
        <.h2(^.className := "text-xs font-medium text-muted-foreground", title),
        content
      )

    private def rows(props: EmailPageProps, items: js.Array[InboxEmail]): VdomNode =
      <.div(
        ^.className := "divide-y divide-border overflow-hidden rounded-lg border border-border bg-card",
        items.toVector.map(row(props, _)).toVdomArray
      )

    private def lists(props: EmailPageProps, result: InboxResult): VdomElement =
      <.div(
        ^.className := "space-y-6",
        section(s"Inbox (${result.inbox.length})")(
          if result.inbox.isEmpty then <.div(^.className := "text-sm text-muted-foreground", "Your inbox is empty.")
          else rows(props, result.inbox)
        ),
        section("Other drafts to review")(
          result.otherDrafts.toVector
            .map(id =>
              DraftDirectiveCard.Component.withKey(id)(
                new DirectiveProps:
                  val draft          = id
                  val threadId       = ""
                  val call           = props.call
                  val signal         = props.signal
                  val openEmailPanel = (owner, _) => props.openThread(owner)
              ): VdomNode
            )
            .toVdomArray
        ).when(result.otherDrafts.nonEmpty),
        section("Snoozed")(rows(props, result.snoozed)).when(result.snoozed.nonEmpty),
        section("Archived")(rows(props, result.archived)).when(result.archived.nonEmpty)
      )

    def render(props: EmailPageProps, s: State): VdomElement =
      val selected = Option(props.selected).filter(_.nonEmpty)
      <.div(
        ^.className := "@container h-full",
        <.div(
          ^.className := "flex h-full",
          <.div(
            ^.className := ("min-w-0 flex-1 overflow-y-auto p-4 @3xl:max-w-sm @3xl:border-r @3xl:border-border" +
              (if selected.isDefined then " hidden @3xl:block" else "")),
            s.error.map(message => <.div(^.className := "text-sm text-destructive", message)),
            <.div(^.className := "text-sm text-muted-foreground", "Loading…").when(s.lists.isEmpty && s.error.isEmpty),
            s.lists.map(lists(props, _))
          ),
          <.div(
            ^.className := ("min-w-0 flex-1 overflow-y-auto p-4" + (if selected.isEmpty then " hidden @3xl:block" else "")),
            selected match
              case None => <.div(^.className := "text-sm text-muted-foreground", "Pick an email to read and answer it here.")
              case Some(id) =>
                val item = s.lists.flatMap(l => (l.inbox ++ l.snoozed ++ l.archived).find(_.emailThreadId == id))
                EmailThreadDetail.Component.withKey(id)(EmailThreadDetail.Props(id, item, props))
          )
        )
      )

  val Component = ScalaComponent
    .builder[EmailPageProps]("EmailPage")
    .initialState(State(lists = None, error = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(_.backend.load)
    .componentDidUpdate(x =>
      if x.prevProps.signal != x.currentProps.signal then x.backend.load else Callback.empty
    )
    .build

object EmailPageExport:
  @JSExportTopLevel("EmailPage")
  val emailPage: js.Function1[EmailPageProps, js.Any] =
    props => EmailPage.Component(props).vdomElement.rawElement
