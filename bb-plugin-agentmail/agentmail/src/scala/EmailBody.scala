package agentmail

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

@js.native
@JSImport("markdown-it", JSImport.Default)
private class MarkdownIt(options: js.Object) extends js.Object:
  def disable(rules: js.Array[String]): MarkdownIt = js.native
  def render(markdown: String): String             = js.native
  val renderer: js.Dynamic                         = js.native

/** An email's body is Markdown: that source is its plain-text version, and its
  * HTML version is rendered from it.
  */
object EmailBody:
  private val renderer: MarkdownIt =
    val md = MarkdownIt(js.Dynamic.literal("breaks" -> true, "linkify" -> true))
      // Both misread text laid out as a plain email: `lheading` makes the lines
      // above a "--" signature separator a heading, and `code` makes indented
      // lines a code block.
      .disable(js.Array("lheading", "code"))
    // Attributes rather than a stylesheet, which some email clients drop.
    md.renderer.rules.table_open = js.Any.fromFunction0(() =>
      """<table border="1" cellpadding="6" style="border-collapse:collapse">""" + "\n"
    )
    md

  /** HTML in `markdown` is escaped, not passed through. */
  def html(markdown: String): String =
    s"""<div style="font-family:Arial,Helvetica,sans-serif">\n${renderer.render(markdown)}</div>\n"""

  /** Sets both versions of the body on an AgentMail draft payload. */
  def set(payload: js.Dynamic, markdown: String): Unit =
    payload.updateDynamic("text")(markdown)
    payload.updateDynamic("html")(html(markdown))
