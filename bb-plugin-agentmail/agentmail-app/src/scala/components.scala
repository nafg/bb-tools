package agentmailapp

import agentmailcore.EmailAddress
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import japgolly.scalajs.react.vdom.svg_<^ as SVG
import org.scalajs.dom

import scala.concurrent.ExecutionContext
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSExportTopLevel

private given ExecutionContext = ExecutionContext.parasitic

private val inputClass =
  "w-full rounded-md border border-input bg-background px-2.5 py-1.5 text-sm " +
    "outline-none focus-visible:ring-2 focus-visible:ring-ring"

private def field(label: String)(control: VdomNode): VdomElement =
  <.label(
    ^.className := "block space-y-1",
    <.span(^.className := "text-xs font-medium text-muted-foreground", label),
    control
  )

private def mailIcon(cls: String): VdomElement =
  SVG.<.svg(
    VdomAttr("className")   := cls,
    VdomAttr("aria-hidden") := "true",
    SVG.^.viewBox           := "0 0 24 24",
    SVG.^.fill              := "none",
    SVG.^.stroke            := "currentColor",
    SVG.^.strokeWidth       := 2,
    SVG.^.strokeLinecap     := "round",
    SVG.^.strokeLinejoin    := "round",
    SVG.<.rect(SVG.^.x := 3, SVG.^.y := 5, SVG.^.width := 18, SVG.^.height := 14, SVG.^.rx := 2),
    SVG.<.path(SVG.^.d := "m3 7 9 6 9-6")
  )

private val AutosaveDelayMs = 1200.0

/** A draft's body text box. It renders only when mounted, so to show other
  * text or make it editable, remake it with a new key.
  *
  * Its text is set through the DOM's `value`, not React's `value` or
  * `defaultValue` props. After every input event React writes the textarea's
  * `defaultValue`, which replaces its text content: with those props, the
  * draft's text, even unchanged; without them, "". In bb's side panel,
  * replacing that text restyles the whole pane, on every keystroke.
  */
private object BodyEditor:
  final case class Props(text: String, readOnly: Boolean, onChange: String => Callback)

  private given Reusability[Props] = Reusability.always

  val Component = ScalaFnComponent.withReuse[Props] { props =>
    <.textarea(
      ^.className := (inputClass + " min-h-40 resize-y read-only:opacity-60"),
      ^.rows      := 10,
      ^.readOnly  := props.readOnly,
      ^.untypedRef {
        case textarea: dom.html.TextArea => textarea.value = props.text
        case _                           => ()
      },
      ^.onChange ==> ((e: ReactEventFromTextArea) => props.onChange(e.target.value))
    )
  }

object DraftCard:
  final case class Props(draft: DraftSummary, call: RpcCall, onChanged: Callback)

  /** What the card shows around the draft's fields, kept when the fields are reloaded. `conversation` is that of the
    * message a reply answers, once loaded.
    */
  final case class View(
      conversation: Option[Either[String, Conversation]],
      showConversation: Boolean,
      showPreview: Boolean
  )

  final case class State(
      /** The `updatedAt` of the version the fields were last loaded from. Unlike `baseline`, saving doesn't change it. */
      loadedVersion: String,
      baseline: DraftSummary,
      to: String,
      cc: String,
      subject: String,
      body: String,
      replacingCustomHtml: Boolean,
      busy: Boolean,
      error: Option[String],
      view: View
  ):
    def dirty: Boolean =
      to != baseline.to.mkString(", ") ||
        cc != baseline.cc.mkString(", ") ||
        subject != baseline.subject ||
        body != baseline.text

    /** Saving an edit to the body replaces the draft's html, so html that the
      * body can't reproduce is kept until the user chooses to replace it.
      */
    def bodyLocked: Boolean = baseline.hasCustomHtml && !replacingCustomHtml

    /** Whether `draft` is a later version than the one these fields were last
      * loaded from or saved as. False for the earlier version the panel still
      * holds between a save and its refetch.
      */
    def supersededBy(draft: DraftSummary): Boolean =
      js.Date.parse(draft.updatedAt) > js.Date.parse(baseline.updatedAt)

  private val initialView = View(conversation = None, showConversation = false, showPreview = false)

  private def stateFrom(draft: DraftSummary, view: View = initialView): State =
    State(
      loadedVersion = draft.updatedAt,
      baseline = draft,
      to = draft.to.mkString(", "),
      cc = draft.cc.mkString(", "),
      subject = draft.subject,
      body = draft.text,
      replacingCustomHtml = false,
      busy = false,
      error = None,
      view = view
    )

  final class Backend($ : BackendScope[Props, State]):
    private var timer: Option[js.timers.SetTimeoutHandle] = None

    def cancelTimer(): Unit =
      timer.foreach(js.timers.clearTimeout)
      timer = None

    private def scheduleSave: Callback = Callback {
      cancelTimer()
      timer = Some(js.timers.setTimeout(AutosaveDelayMs)(runSave()))
    }

    private def runSave(): Unit =
      val props = $.props.runNow()
      val state = $.state.runNow()
      if state.dirty && !state.supersededBy(props.draft) then
        val base    = state.baseline
        val changes = js.Dynamic.literal("draftId" -> props.draft.draftId)
        if state.to != base.to.mkString(", ") then changes.updateDynamic("to")(EmailAddress.splitList(state.to).toJSArray)
        if state.cc != base.cc.mkString(", ") then changes.updateDynamic("cc")(EmailAddress.splitList(state.cc).toJSArray)
        if state.subject != base.subject then changes.updateDynamic("subject")(state.subject)
        if state.body != base.text then changes.updateDynamic("text")(state.body)
        props.call("saveDraft", changes).toFuture.onComplete { result =>
          val update = result.fold(
            e => $.modState(_.copy(error = Some(errorMessage(e)))),
            saved => $.modState(_.copy(baseline = saved.asInstanceOf[DraftSummary], error = None))
          )
          update.runNow()
        }

    private def edit(f: State => State): Callback =
      $.modState(f) >> scheduleSave

    def setField(f: (State, String) => State)(e: ReactEventFromInput): Callback =
      val value = e.target.value
      edit(s => f(s, value))

    def adopt(draft: DraftSummary): Callback =
      $.modState(s => stateFrom(draft, s.view))

    private def modView(f: View => View): Callback =
      $.modState(s => s.copy(view = f(s.view)))

    def loadConversation: Callback =
      $.props.flatMap { props =>
        if !props.draft.isReply then Callback.empty
        else
          Callback.future(
            props
              .call("replyContext", js.Dynamic.literal("messageId" -> props.draft.inReplyTo))
              .toFuture
              .map(result => modView(_.copy(conversation = Some(Right(result.asInstanceOf[Conversation])))))
              .recover { case e => modView(_.copy(conversation = Some(Left(errorMessage(e))))) }
          )
      }

    private def addCc(field: String): Callback =
      edit(s => s.copy(cc = if s.cc.isBlank then field else s"${s.cc.stripTrailing}, $field"))

    /** Loads a later version of the draft (agent revision, refetch) unless
      * that would clobber unsaved edits.
      */
    def reconcile(next: DraftSummary): Callback =
      $.state.flatMap(s => adopt(next).when_(!s.dirty && s.supersededBy(next)))

    private def act(run: => scala.concurrent.Future[Callback]): Callback =
      $.modState(_.copy(busy = true, error = None)) >>
        Callback.future(
          run.recover { case e => $.modState(_.copy(error = Some(errorMessage(e)))) }
            .map(_ >> $.modState(_.copy(busy = false)))
        )

    def send: Callback =
      $.props.flatMap { props =>
        act(
          props
            .call("sendDraft", js.Dynamic.literal("draftId" -> props.draft.draftId))
            .toFuture
            .map(_ => props.onChanged)
        )
      }

    def discard: Callback =
      $.props.flatMap { props =>
        if !dom.window.confirm("Discard this draft?") then Callback.empty
        else
          act(
            props
              .call("discardDraft", js.Dynamic.literal("draftId" -> props.draft.draftId))
              .toFuture
              .map(_ => props.onChanged)
          )
      }

    /** The message a reply answers, open, with the rest of its conversation on request. */
    private def replyingTo(draft: DraftSummary, view: View): VdomNode =
      view.conversation match
        case None =>
          <.div(^.className := "text-xs text-muted-foreground", "Loading the message this replies to…")
        case Some(Left(message)) =>
          <.div(^.className := "text-xs text-destructive", s"Couldn't load the message this replies to: $message")
        case Some(Right(conversation)) =>
          val messages = conversation.messages.toVector
          val answered = messages.indexWhere(_.messageId == draft.inReplyTo)
          val newer    = messages.size - 1 - answered
          React.Fragment(
            <.div(
              ^.className := "space-y-2 rounded-md border-l-2 border-primary bg-background p-3",
              <.div(^.className := "text-xs font-medium text-muted-foreground", "Replying to"),
              if answered < 0 then
                <.div(^.className := "text-xs text-muted-foreground", "That message isn't in its conversation.")
              else MessageView.Component(MessageView.Props(messages(answered), Correspondents.of(messages))),
              <.div(
                ^.className := "text-xs text-destructive",
                if newer == 1 then "A later message has come in since this one."
                else s"$newer later messages have come in since this one."
              ).when(answered >= 0 && newer > 0),
              toggle(
                s"Whole conversation (${messages.size} messages)",
                view.showConversation,
                modView(v => v.copy(showConversation = !v.showConversation))
              )
            ),
            if view.showConversation then
              ConversationView.Component(ConversationView.Props(messages, Some(draft.inReplyTo)))
            else EmptyVdom
          )

    /** The conversation's addresses that the reply isn't addressed to, each with a button to Cc it. */
    private def leftOff(s: State): TagMod =
      s.view.conversation.flatMap(_.toOption).fold(TagMod.empty) { conversation =>
        val addressed = (EmailAddress.splitList(s.to) ++ EmailAddress.splitList(s.cc)).flatMap(EmailAddress.bare).toSet
        val missing   = conversation.participants.toList.filterNot(p => EmailAddress.bare(p).exists(addressed))
        <.div(
          ^.className := "space-y-1.5 rounded-md border border-border bg-accent/50 px-3 py-2 text-xs",
          <.div(^.className := "font-medium", "Earlier in this conversation, but not on this reply:"),
          missing.map { participant =>
            <.div(
              ^.key       := participant,
              ^.className := "flex items-center justify-between gap-2",
              <.span(^.className := "min-w-0 truncate", participant),
              <.button(
                ^.`type`    := "button",
                ^.className := "shrink-0 rounded-md border border-border px-2 py-0.5 hover:bg-accent",
                ^.onClick --> addCc(participant),
                "Add to Cc"
              )
            ): VdomNode
          }.toVdomArray
        ).when(missing.nonEmpty)
      }

    private def sendLabel(recipients: List[String]): String =
      recipients match
        case Nil           => "Send"
        case first :: Nil  => s"Send to ${EmailAddress.label(first)}"
        case first :: more => s"Send to ${EmailAddress.label(first)} +${more.size}"

    def render(props: Props, s: State): VdomElement =
      val draft      = props.draft
      val stale      = s.dirty && s.supersededBy(draft)
      val to         = EmailAddress.splitList(s.to)
      val recipients = to ++ EmailAddress.splitList(s.cc)
      val canSend    = s.body.trim.nonEmpty && to.nonEmpty
      <.div(
        ^.className := "space-y-3 rounded-lg border border-border bg-card p-4 text-sm",
        <.div(
          ^.className := "flex items-baseline justify-between gap-2",
          ^.title     := s"Draft ${draft.draftId}",
          <.div(^.className := "shrink-0 font-medium", if draft.isReply then "Reply to review" else "Email to review"),
          <.div(^.className := "min-w-0 truncate text-xs text-muted-foreground", draft.subject).when(draft.isReply)
        ),
        <.div(
          ^.className := "flex items-center justify-between rounded-md border border-border bg-accent/50 px-3 py-2 text-xs",
          <.span("This draft was updated elsewhere while you were editing."),
          <.button(
            ^.`type`    := "button",
            ^.className := "rounded-md border border-border px-2 py-1 hover:bg-accent",
            ^.onClick --> adopt(draft),
            "Load latest"
          )
        ).when(stale),
        replyingTo(draft, s.view).when(draft.isReply),
        field("To")(
          <.input(^.className := inputClass, ^.value := s.to, ^.onChange ==> setField((st, v) => st.copy(to = v)))
        ),
        field("Cc")(
          <.input(^.className := inputClass, ^.value := s.cc, ^.onChange ==> setField((st, v) => st.copy(cc = v)))
        ),
        leftOff(s).when(draft.isReply),
        field("Subject")(
          <.input(
            ^.className := inputClass,
            ^.value     := s.subject,
            ^.onChange ==> setField((st, v) => st.copy(subject = v))
          )
        ).unless(draft.isReply),
        field(if s.bodyLocked then "Plain-text version" else "Body (Markdown)")(
          BodyEditor.Component.withKey(s"${s.loadedVersion} locked=${s.bodyLocked}")(
            BodyEditor.Props(s.body, s.bodyLocked, text => edit(_.copy(body = text)))
          )
        ),
        <.div(
          ^.className := "flex items-center justify-between gap-2 rounded-md border border-border bg-accent/50 px-3 py-2 text-xs",
          <.span(
            "This email's formatting was written separately from its text. If you edit the text, " +
              "the formatting is replaced with what the text gives as Markdown."
          ),
          <.button(
            ^.`type`    := "button",
            ^.className := "shrink-0 rounded-md border border-border px-2 py-1 hover:bg-accent",
            ^.onClick --> $.modState(_.copy(replacingCustomHtml = true)),
            "Edit text"
          )
        ).when(s.bodyLocked),
        // The saved draft's html, since the panel's draft lags behind it until the refetch.
        <.div(
          ^.className := "space-y-1",
          toggle("Preview as formatted email", s.view.showPreview, modView(v => v.copy(showPreview = !v.showPreview))),
          <.div(
            ^.className := "rounded-md border border-border p-2",
            EmailHtmlFrame.Component(EmailHtmlFrame.Props(s.baseline.html, "Formatted email preview"))
          ).when(s.view.showPreview)
        ).when(s.baseline.html.nonEmpty),
        <.div(
          ^.className := "space-y-0.5 text-xs text-muted-foreground",
          <.div(^.className := "font-medium", "Attachments"),
          draft.attachments.map(name => <.div(^.key := name, ^.className := "font-mono", name): VdomNode).toVdomArray
        ).when(draft.attachments.nonEmpty),
        s.error.map(message => <.div(^.className := "text-xs text-destructive", message)),
        <.div(
          ^.className := "flex items-center justify-between gap-2",
          <.span(^.className := "text-xs text-muted-foreground", if s.dirty then "Saving…" else "Saved"),
          <.div(
            ^.className := "flex items-center gap-2",
            <.button(
              ^.`type`    := "button",
              ^.disabled  := s.busy,
              ^.className := "rounded-md border border-border px-3 py-1.5 text-sm hover:bg-accent disabled:opacity-50",
              ^.onClick --> discard,
              "Discard"
            ),
            <.button(
              ^.`type`   := "button",
              ^.disabled := (s.busy || s.dirty || !canSend),
              (^.title := "Waiting for your edits to save").when(s.dirty),
              ^.className := "rounded-md bg-primary px-3 py-1.5 text-sm font-medium text-primary-foreground hover:bg-primary/90 disabled:opacity-50",
              ^.onClick --> send,
              sendLabel(recipients)
            )
          )
        )
      )

  val Component = ScalaComponent
    .builder[Props]("DraftCard")
    .initialStateFromProps(p => stateFrom(p.draft))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(_.backend.loadConversation)
    .componentDidUpdate(x => x.backend.reconcile(x.currentProps.draft))
    .componentWillUnmount(x => Callback(x.backend.cancelTimer()))
    .build

object EmailThreadCard:
  final case class Props(thread: EmailThreadSummary, call: RpcCall)

  final case class State(
      expanded: Boolean,
      conversation: Option[Conversation],
      error: Option[String]
  )

  final class Backend($ : BackendScope[Props, State]):
    private def load: Callback =
      $.props.flatMap { props =>
        Callback.future(
          props
            .call("threadMessages", js.Dynamic.literal("emailThreadId" -> props.thread.emailThreadId))
            .toFuture
            .map(result => $.modState(_.copy(conversation = Some(result.asInstanceOf[Conversation]), error = None)))
            .recover { case e => $.modState(_.copy(error = Some(errorMessage(e)))) }
        )
      }

    def toggle: Callback =
      $.state.flatMap { s =>
        val opening = !s.expanded
        $.modState(_.copy(expanded = opening)) >>
          (if opening && s.conversation.isEmpty then load else Callback.empty)
      }

    def render(props: Props, s: State): VdomElement =
      val thread = props.thread
      <.div(
        ^.className := "rounded-lg border border-border bg-card text-sm",
        <.button(
          ^.`type`    := "button",
          ^.className := "flex w-full items-center justify-between gap-2 px-4 py-3 text-left hover:bg-accent/50",
          ^.onClick --> toggle,
          <.span(
            ^.className := "min-w-0",
            <.span(
              ^.className := "block truncate font-medium",
              if thread.subject.nonEmpty then thread.subject else "(no subject)"
            ),
            <.span(
              ^.className := "block truncate text-xs text-muted-foreground",
              s.conversation.fold(s"with ${thread.counterparty}") { c =>
                val count = c.messages.length
                s"with ${c.participants.map(EmailAddress.label).mkString(", ")} · $count message${if count == 1 then "" else "s"}"
              }
            )
          ),
          <.span(^.className := "text-xs text-muted-foreground", if s.expanded then "▾" else "▸")
        ),
        <.div(
          ^.className := "border-t border-border px-4 py-2",
          s.error.map(message => <.div(^.className := "py-1 text-xs text-destructive", message)),
          <.div(^.className := "py-1 text-xs text-muted-foreground", "Loading…")
            .when(s.conversation.isEmpty && s.error.isEmpty),
          s.conversation.map(c => ConversationView.Component(ConversationView.Props(c.messages.toVector, None)))
        ).when(s.expanded)
      )

  val Component = ScalaComponent
    .builder[Props]("EmailThreadCard")
    .initialState(State(expanded = false, conversation = None, error = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .build

object EmailPanel:
  final case class State(
      loaded: Boolean,
      drafts: Vector[DraftSummary],
      threads: Vector[EmailThreadSummary],
      error: Option[String]
  )

  final class Backend($ : BackendScope[PanelProps, State]):
    def load: Callback =
      $.props.flatMap { props =>
        Callback.future(
          props
            .call("emailState", js.Dynamic.literal("threadId" -> props.threadId))
            .toFuture
            .map { result =>
              val state = result.asInstanceOf[EmailStateResult]
              $.modState(
                _.copy(loaded = true, drafts = state.drafts.toVector, threads = state.threads.toVector, error = None)
              )
            }
            .recover { case e => $.modState(_.copy(loaded = true, error = Some(errorMessage(e)))) }
        )
      }

    def render(props: PanelProps, s: State): VdomElement =
      <.div(
        ^.className := "space-y-4",
        s.error.map(message => <.div(^.className := "text-sm text-destructive", message)),
        <.div(^.className := "text-sm text-muted-foreground", "Loading…")
          .when(!s.loaded && s.error.isEmpty),
        <.div(
          ^.className := "text-sm text-muted-foreground",
          "No email activity in this thread yet. Ask the agent to draft an email; it will appear here for your review."
        ).when(s.loaded && s.drafts.isEmpty && s.threads.isEmpty && s.error.isEmpty),
        s.drafts
          .map(d => DraftCard.Component.withKey(d.draftId)(DraftCard.Props(d, props.call, load)): VdomNode)
          .toVdomArray,
        <.div(
          ^.className := "space-y-2",
          <.div(^.className := "text-xs font-medium text-muted-foreground", "Email threads"),
          s.threads
            .map(t => EmailThreadCard.Component.withKey(t.emailThreadId)(EmailThreadCard.Props(t, props.call)): VdomNode)
            .toVdomArray
        ).when(s.threads.nonEmpty)
      )

  val Component = ScalaComponent
    .builder[PanelProps]("EmailPanel")
    .initialState(State(loaded = false, drafts = Vector.empty, threads = Vector.empty, error = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(_.backend.load)
    .componentDidUpdate(x =>
      if x.prevProps.signal != x.currentProps.signal then x.backend.load else Callback.empty
    )
    .build

/** `::agentmail{}`: opens the Email panel of the thread the message is in. */
object EmailActivityCard:
  val Component = ScalaFnComponent[DirectiveProps] { props =>
    <.button(
      ^.`type`    := "button",
      ^.className := "my-1 flex items-center gap-2 rounded-lg border border-border bg-card px-3 py-2 text-sm hover:bg-accent",
      ^.onClick --> Callback(props.openEmailPanel(props.threadId, null)),
      mailIcon("h-4 w-4 text-muted-foreground"),
      <.span("Email activity in this thread"),
      <.span(^.className := "text-xs text-muted-foreground", "Open Email panel →")
    )
  }

/** `::agentmail{draft="…"}`: the draft's recipients, subject and opening text,
  * and what became of it. Clicking a pending or sent draft opens the Email
  * panel of the thread that owns it, beside the thread the card is in, so a
  * draft a subthread filed can be reviewed and sent from its parent.
  */
object DraftDirectiveCard:
  final case class State(card: Option[DraftCardResult], error: Option[String])

  private val cardClass = "my-1 block w-full space-y-1 rounded-lg border border-border bg-card px-3 py-2 text-left text-sm"
  private val mutedLine = "block truncate text-xs text-muted-foreground"

  private def names(fields: js.Array[String]): String = fields.map(EmailAddress.label).mkString(", ")

  private def formatTime(unixSeconds: Double): String =
    new js.Date(unixSeconds * 1000).toLocaleString()

  final class Backend($ : BackendScope[DirectiveProps, State]):
    def load: Callback =
      $.props.flatMap { props =>
        Callback.future(
          props
            .call("draftCard", js.Dynamic.literal("draftId" -> props.draft.getOrElse("")))
            .toFuture
            .map(result => $.setState(State(Some(result.asInstanceOf[DraftCardResult]), None)))
            .recover { case e => $.modState(_.copy(error = Some(errorMessage(e)))) }
        )
      }

    private def heading(text: String, owner: Option[VdomNode]): VdomElement =
      <.span(
        ^.className := "flex items-center gap-2",
        mailIcon("h-4 w-4 shrink-0 text-muted-foreground"),
        <.span(^.className := "font-medium", text),
        owner.map(o => <.span(^.className := "ml-auto min-w-0 truncate text-xs text-muted-foreground", o))
      )

    private def summaryLines(summary: DraftCardSummary, action: String): TagMod =
      val cc = summary.cc.getOrElse(js.Array())
      val addressed = Seq(
        Option.when(summary.to.nonEmpty)("To: " + names(summary.to)),
        Option.when(cc.nonEmpty)("Cc: " + names(cc))
      ).flatten.mkString(" · ")
      TagMod(
        <.span(^.className := mutedLine, addressed).when(addressed.nonEmpty),
        <.span(^.className := mutedLine, "Subject: " + summary.subject).when(summary.subject.nonEmpty),
        <.span(^.className := mutedLine, summary.preview).when(summary.preview.nonEmpty),
        <.span(
          ^.className := "flex items-center justify-between gap-2 text-xs text-muted-foreground",
          <.span(
            if summary.attachmentCount == 1 then "📎 1 attachment"
            else if summary.attachmentCount > 1 then s"📎 ${summary.attachmentCount} attachments"
            else ""
          ),
          <.span(action)
        )
      )

    def render(props: DirectiveProps, s: State): VdomElement =
      (s.error, s.card) match
        case (Some(message), _) =>
          <.div(
            ^.className := cardClass,
            heading("Email draft", None),
            <.span(^.className := "block text-xs text-destructive", s"Couldn't load this draft: $message")
          )
        case (None, None) =>
          <.div(^.className := cardClass, heading("Email draft", None), <.span(^.className := mutedLine, "Loading…"))
        case (None, Some(card)) =>
          val ownerThreadId = card.ownerThreadId.getOrElse("")
          val ownerTitle    = card.ownerTitle.toOption.flatMap(Option(_))
          val owner: Option[VdomNode] =
            Option.when(ownerThreadId.nonEmpty && ownerThreadId != props.threadId)(
              s"from ${ownerTitle.getOrElse("another thread")}"
            )
          def openable(content: TagMod*): VdomElement =
            <.button(
              ^.`type`    := "button",
              ^.className := (cardClass + " hover:bg-accent"),
              ^.onClick --> Callback(props.openEmailPanel(ownerThreadId, ownerTitle.orNull)),
              TagMod(content*)
            )
          val settled = card.settledAt.toOption.map(formatTime)
          card.status match
            case "pending" =>
              val summary = card.summary.get
              openable(
                heading(if summary.isReply then "Reply draft to review" else "Email draft to review", owner),
                summaryLines(summary, "Review →")
              )
            case "sent" =>
              openable(
                heading(settled.fold("Email sent")(t => s"Email sent $t"), owner),
                summaryLines(card.summary.get, "View email →")
              )
            case "discarded" =>
              <.div(^.className := cardClass, heading(settled.fold("Email draft discarded")(t => s"Email draft discarded $t"), owner))
            case _ =>
              <.div(
                ^.className := cardClass,
                heading("Email draft", None),
                <.span(^.className := mutedLine, "No longer awaiting review")
              )

  val Component = ScalaComponent
    .builder[DirectiveProps]("DraftDirectiveCard")
    .initialState(State(card = None, error = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(_.backend.load)
    .componentDidUpdate(x =>
      if x.prevProps.signal != x.currentProps.signal then x.backend.load else Callback.empty
    )
    .build

object AgentmailDirective:
  val Component = ScalaFnComponent[DirectiveProps] { props =>
    if props.draft.exists(_.nonEmpty) then DraftDirectiveCard.Component(props)
    else EmailActivityCard.Component(props)
  }

/** Raw function components consumed by app.tsx: React calls each with the
  * plain-JS props object and receives the rendered element.
  */
object Exports:
  @JSExportTopLevel("EmailPanel")
  val emailPanel: js.Function1[PanelProps, js.Any] =
    props => EmailPanel.Component(props).vdomElement.rawElement

  @JSExportTopLevel("AgentmailDirective")
  val agentmailDirective: js.Function1[DirectiveProps, js.Any] =
    props => AgentmailDirective.Component(props).vdomElement.rawElement
