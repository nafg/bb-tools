package agentmailapp

import agentmailcore.{EmailAddress, EmailSignature}
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import org.scalajs.dom

import scala.scalajs.js

/** Part of an email body, as HTML or as plain text. */
enum EmailContent:
  case Html(html: String)
  case Text(text: String)

/** A message's new text, divided into what it says and its signature where the signature is marked, and the start
  * of what it says on one line.
  */
final case class MessageParts(body: EmailContent, signature: Option[EmailContent], snippet: String)

object MessageParts:
  private val SnippetLength = 160

  /** Elements that mark a signature: Gmail's, Thunderbird's and Outlook's. */
  private val SignatureSelector = ".gmail_signature, .moz-signature, #Signature"

  private def oneLine(text: String): String =
    text.split("\\s+").filter(_.nonEmpty).mkString(" ").take(SnippetLength)

  /** AgentMail's "Sent via AgentMail" footer: the block holding its link. */
  private def agentMailFooters(doc: dom.Document): Seq[dom.Element] =
    doc
      .querySelectorAll("a[href^='https://agentmail.to']")
      .toSeq
      .flatMap(link => Option(link.parentNode).collect { case e: dom.Element => e })
      .filter(_.textContent.trim.startsWith("Sent via"))

  private val LineBreakSelector = "br, p, div, li, tr, td, h1, h2, h3, h4, h5, h6, blockquote"

  /** The text of `body` as a reader sees it: words on separate lines stay separate. */
  private def readableText(body: dom.HTMLElement): String =
    val copy = body.cloneNode(deep = true).asInstanceOf[dom.HTMLElement]
    copy.querySelectorAll(LineBreakSelector).foreach(_.appendChild(dom.document.createTextNode(" ")))
    copy.textContent

  private def isBlank(node: dom.Node): Boolean =
    node match
      case e: dom.Element => e.textContent.isBlank && e.querySelector("img, table, hr") == null && e.tagName != "IMG"
      case other          => other.textContent.isBlank

  /** Removes the blank lines and empty blocks at the end of `element`, as a removed signature leaves behind. */
  private def trimTrailingBlank(element: dom.Node): Unit =
    Option(element.lastChild).foreach { last =>
      if isBlank(last) then
        element.removeChild(last)
        trimTrailingBlank(element)
      else trimTrailingBlank(last)
    }

  private def ofHtml(html: String): MessageParts =
    val doc       = new dom.DOMParser().parseFromString(html, dom.MIMEType.`text/html`).asInstanceOf[dom.html.Document]
    val wholeText = Option(doc.body).fold("")(readableText)
    val marked    = (doc.querySelectorAll(SignatureSelector).toSeq ++ agentMailFooters(doc)).distinct
    // A signature nested inside another is part of that one.
    val signatures = marked.filterNot(e => marked.exists(other => (other ne e) && other.contains(e)))
    val signatureHtml = signatures.map(_.outerHTML).mkString
    signatures.foreach(e => e.parentNode.removeChild(e))
    val bodyText = Option(doc.body).fold("")(readableText)
    if signatures.isEmpty || bodyText.isBlank then MessageParts(EmailContent.Html(html), None, oneLine(wholeText))
    else
      trimTrailingBlank(doc.body)
      MessageParts(EmailContent.Html(doc.documentElement.outerHTML), Some(EmailContent.Html(signatureHtml)), oneLine(bodyText))

  def of(message: EmailMessage): MessageParts =
    if message.newHtml.nonEmpty then ofHtml(message.newHtml)
    else
      val (body, signature) = EmailSignature.splitPlainText(message.newText)
      MessageParts(EmailContent.Text(body), signature.map(EmailContent.Text(_)), oneLine(body))

/** Email HTML in a frame as tall as its content, so it has no scroll box of its own. Its scripts don't run. */
object EmailHtmlFrame:
  final case class Props(html: String, accessibleName: String)

  private val ColorAttributeSelector =
    "[bgcolor], [background], [text], font[color], [style*='color' i], [style*='background' i]"

  /** Whether `html` sets any color itself, and so may not be readable on a background it doesn't expect. */
  private def setsColors(html: String): Boolean =
    val doc = new dom.DOMParser().parseFromString(html, dom.MIMEType.`text/html`)
    doc.querySelector(ColorAttributeSelector) != null ||
    doc.querySelectorAll("style").exists(style => "(?i)color|background".r.findFirstIn(style.textContent).isDefined)

  /** Email that sets colors is written for a white page with black text, so it gets one; other email gets bb's colors. */
  private def themed(html: String): String =
    val hostStyle = dom.window.getComputedStyle(dom.document.body)
    val colors =
      if setsColors(html) then "color-scheme: light; background-color: white; color: black;"
      else
        // A frame whose color scheme differs from the page's gets an opaque background from the browser.
        s"color-scheme: ${hostStyle.getPropertyValue("color-scheme")}; background-color: transparent; color: ${hostStyle.color};"
    s"""<style>
       |html, body {
       |  margin: 0;
       |  font-family: ${hostStyle.fontFamily};
       |  font-size: 14px;
       |  $colors
       |}
       |img { max-width: 100%; height: auto; }
       |</style>
       |$html""".stripMargin

  final class Backend($ : BackendScope[Props, Unit]):
    private var frame: Option[dom.html.IFrame] = None
    private var observer: Option[dom.ResizeObserver] = None
    private var fittedWidth = -1.0

    /** Sets the frame's height to its content's; measured at no height, since a document is never shorter than its frame. */
    private def fit(): Unit =
      // Before the frame's document loads, it has none to measure; its load event fits it then.
      for
        f    <- frame
        doc  <- Option(f.contentDocument)
        root <- Option(doc.documentElement)
      do
        f.style.height = "0px"
        f.style.height = s"${root.scrollHeight}px"

    val attach: dom.html.IFrame => Unit = f =>
      frame = Option(f)
      observer.foreach(_.disconnect())
      observer = frame.map { f =>
        // Refits when the frame's width changes, which rewraps its content; not on the height changes fit makes.
        val o = new dom.ResizeObserver((entries, _) =>
          entries.headOption.foreach { entry =>
            if entry.contentRect.width != fittedWidth then
              fittedWidth = entry.contentRect.width
              fit()
          }
        )
        o.observe(f)
        o
      }

    def detach: Callback = Callback(observer.foreach(_.disconnect()))

    def render(props: Props): VdomElement =
      <.iframe(
        ^.title     := props.accessibleName,
        ^.className := "block w-full border-0",
        ^.height    := "0px",
        // Same origin, so the frame's content can be measured; without allow-scripts, nothing in it runs.
        VdomAttr("sandbox")        := "allow-same-origin",
        VdomAttr("referrerPolicy") := "no-referrer",
        VdomAttr("srcDoc")         := themed(props.html),
        ^.onLoad --> Callback(fit()),
        ^.untypedRef {
          case f: dom.html.IFrame => attach(f)
          case _                  => ()
        }
      )

  val Component = ScalaComponent
    .builder[Props]("EmailHtmlFrame")
    .backend(new Backend(_))
    .render($ => $.backend.render($.props))
    .componentWillUnmount(_.backend.detach)
    .build

private def renderContent(content: EmailContent, accessibleName: String): VdomElement =
  content match
    case EmailContent.Html(html) => EmailHtmlFrame.Component(EmailHtmlFrame.Props(html, accessibleName))
    case EmailContent.Text(text) =>
      <.div(^.className := "whitespace-pre-wrap text-sm", if text.nonEmpty then text else "(no text)")

private val toggleClass = "cursor-pointer text-xs text-muted-foreground hover:text-foreground"

def toggle(label: String, open: Boolean, onClick: Callback): VdomElement =
  <.button(^.`type` := "button", ^.className := toggleClass, ^.onClick --> onClick, (if open then "▾ " else "▸ ") + label)

private def dateOf(timestamp: String): js.Date = new js.Date(timestamp)

private def sameDay(a: js.Date, b: js.Date): Boolean =
  a.getFullYear() == b.getFullYear() && a.getMonth() == b.getMonth() && a.getDate() == b.getDate()

private def localeString(date: js.Date, options: js.Dynamic): String =
  date.asInstanceOf[js.Dynamic].toLocaleString(js.undefined, options).asInstanceOf[String]

/** A message's local date and time, like "Mon, Dec 14, 6:21 PM"; with the year when it isn't this year's. */
def fullTime(timestamp: String): String =
  val date    = dateOf(timestamp)
  val options = js.Dynamic.literal(weekday = "short", month = "short", day = "numeric", hour = "numeric", minute = "2-digit")
  if date.getFullYear() != new js.Date().getFullYear() then options.updateDynamic("year")("numeric")
  localeString(date, options)

/** A message's local time if it is from today, otherwise its date. */
private def shortTime(timestamp: String): String =
  val date = dateOf(timestamp)
  val now  = new js.Date()
  if sameDay(date, now) then localeString(date, js.Dynamic.literal(hour = "numeric", minute = "2-digit"))
  else
    val options = js.Dynamic.literal(month = "short", day = "numeric")
    if date.getFullYear() != now.getFullYear() then options.updateDynamic("year")("numeric")
    localeString(date, options)

/** Who wrote and received the messages of one conversation, named for a reader. `ownAddress` is this inbox's, bare. */
final case class Correspondents(ownAddress: String):
  private def isOwn(field: String): Boolean = ownAddress.nonEmpty && EmailAddress.bare(field).contains(ownAddress)

  def sender(message: EmailMessage): String =
    if message.direction == "sent" then "You" else EmailAddress.label(message.from)

  def recipients(fields: Iterable[String]): String =
    fields.map(f => if isOwn(f) then "you" else EmailAddress.label(f)).mkString(", ")

object Correspondents:
  def of(conversation: Conversation): Correspondents =
    Correspondents(conversation.ownAddress)

/** One message, open: who sent it to whom and when, what it says, and its signature and whole original on request.
  * With `onFold`, clicking the line that says who sent it to whom folds it.
  */
object MessageView:
  final case class Props(message: EmailMessage, correspondents: Correspondents, onFold: Option[Callback] = None)

  final case class State(showSignature: Boolean, showOriginal: Boolean)

  val Component = ScalaComponent
    .builder[Props]("MessageView")
    .initialState(State(showSignature = false, showOriginal = false))
    .render { $ =>
      val m      = $.props.message
      val names  = $.props.correspondents
      val parts  = MessageParts.of(m)
      val s      = $.state
      val quoted = m.html != m.newHtml || m.text != m.newText
      val original: EmailContent =
        if m.html.nonEmpty then EmailContent.Html(m.html) else EmailContent.Text(m.text)
      <.div(
        ^.className := "space-y-2",
        <.div(
          ^.className := "flex items-baseline gap-2 text-xs",
          $.props.onFold.whenDefined(fold =>
            TagMod(^.className := "cursor-pointer hover:bg-accent/50", ^.title := "Fold", ^.onClick --> fold)
          ),
          <.span(
            ^.className := ("shrink-0 font-medium " + (if m.direction == "sent" then "text-primary" else "text-foreground")),
            names.sender(m)
          ),
          <.span(
            ^.className := "min-w-0 truncate text-muted-foreground",
            "→ " + names.recipients(m.to.toSeq),
            (if m.cc.nonEmpty then s", cc ${names.recipients(m.cc.toSeq)}" else "")
          ),
          <.span(^.className := "ml-auto shrink-0 text-muted-foreground", fullTime(m.timestamp))
        ),
        Option(m.authenticationWarning).map(warning =>
          <.div(^.className := "rounded-md border border-destructive/50 px-2 py-1 text-xs text-destructive", warning)
        ),
        renderContent(parts.body, s"Email from ${names.sender(m)}"),
        <.div(
          ^.className := "text-xs text-muted-foreground",
          m.attachments
            .map(a => <.div(^.key := a.attachmentId, ^.className := "font-mono", s"📎 ${a.filename}"): VdomNode)
            .toVdomArray
        ).when(m.attachments.nonEmpty),
        <.div(
          ^.className := "flex flex-wrap gap-3",
          parts.signature.map(_ => toggle("Signature", s.showSignature, $.modState(st => st.copy(showSignature = !st.showSignature)))),
          toggle("Whole original, with quoted history", s.showOriginal, $.modState(st => st.copy(showOriginal = !st.showOriginal)))
            .when(quoted)
        ).when(parts.signature.nonEmpty || quoted),
        parts.signature
          .filter(_ => s.showSignature)
          .map(signature => <.div(^.className := "opacity-80", renderContent(signature, "Signature"))),
        <.div(^.className := "rounded-md border border-border p-2", renderContent(original, "Whole original email"))
          .when(s.showOriginal)
      )
    }
    .build

/** A conversation's messages, oldest first: the newest message and `highlighted` open, the rest folded to a line
  * each, and a long run of folded messages in the middle folded to one line.
  */
object ConversationView:
  final case class Props(conversation: Conversation, highlighted: Option[String]):
    val messages: Vector[EmailMessage] = conversation.messages.toVector

  final case class State(open: Set[String], showAll: Boolean)

  /** Folded messages before the newest few that fold into one line, when there are at least this many. */
  private val FoldedRunMinimum = 3
  private val NewestShownFolded = 2

  private def initialState(props: Props): State =
    State(props.messages.lastOption.map(_.messageId).toSet ++ props.highlighted, showAll = false)

  private sealed trait Row
  private final case class MessageRow(message: EmailMessage, open: Boolean) extends Row
  private final case class HiddenRun(count: Int) extends Row

  private def rows(props: Props, s: State): Vector[Row] =
    val messages = props.messages
    val hideable = messages.indices.filter(i =>
      i > 0 && i < messages.size - 1 - NewestShownFolded && !s.open(messages(i).messageId)
    ).toSet
    val hiding = !s.showAll && hideable.size >= FoldedRunMinimum
    messages.zipWithIndex.foldLeft(Vector.empty[Row]) { case (acc, (m, i)) =>
      if hiding && hideable(i) then
        acc.lastOption match
          case Some(HiddenRun(n)) => acc.init :+ HiddenRun(n + 1)
          case _                  => acc :+ HiddenRun(1)
      else acc :+ MessageRow(m, s.open(m.messageId))
    }

  val Component = ScalaComponent
    .builder[Props]("ConversationView")
    .initialStateFromProps(initialState)
    .render { $ =>
      val props          = $.props
      val correspondents = Correspondents.of(props.conversation)
      def flip(id: String) = $.modState(s => s.copy(open = if s.open(id) then s.open - id else s.open + id))
      <.div(
        ^.className := "divide-y divide-border",
        rows(props, $.state).zipWithIndex.map {
          case (MessageRow(m, open), _) =>
            val highlight = if props.highlighted.contains(m.messageId) then " border-l-2 border-primary pl-2" else ""
            if open then
              <.div(
                ^.key       := m.messageId,
                ^.className := ("py-2" + highlight),
                MessageView.Component(MessageView.Props(m, correspondents, Some(flip(m.messageId))))
              ): VdomNode
            else
              <.button(
                ^.key       := m.messageId,
                ^.`type`    := "button",
                ^.className := ("flex w-full items-baseline gap-2 py-1.5 text-left text-xs hover:bg-accent/50" + highlight),
                ^.onClick --> flip(m.messageId),
                Option(m.authenticationWarning).map(warning =>
                  <.span(^.className := "shrink-0 text-destructive", ^.title := warning, "⚠")
                ),
                <.span(
                  ^.className := ("shrink-0 font-medium " + (if m.direction == "sent" then "text-primary" else "")),
                  correspondents.sender(m)
                ),
                <.span(^.className := "min-w-0 flex-1 truncate text-muted-foreground", MessageParts.of(m).snippet),
                <.span(^.className := "shrink-0 text-muted-foreground", shortTime(m.timestamp))
              ): VdomNode
          case (HiddenRun(count), i) =>
            <.button(
              ^.key       := s"hidden-$i",
              ^.`type`    := "button",
              ^.className := "w-full py-1.5 text-center text-xs text-muted-foreground hover:bg-accent/50",
              ^.onClick --> $.modState(_.copy(showAll = true)),
              s"··· $count more ···"
            ): VdomNode
        }.toVdomArray
      )
    }
    .build
