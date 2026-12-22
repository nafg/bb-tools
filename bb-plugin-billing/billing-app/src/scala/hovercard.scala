package billingapp

import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*

import org.scalajs.dom

import scala.scalajs.js

/** The card with the full detail of the mark under the pointer. It alone knows what is pointed at, so pointing redraws
  * the card and nothing else.
  */
object HoverCard:
  /** `detail` is what the card says of the mark with these keys; none when the page has no such mark any more. */
  final case class Props(detail: Vector[String] => Option[TagMod])

  /** The mark pointed at, by its keys, and where the card goes, in window pixels. */
  final case class Shown(keys: Vector[String], left: Double, width: Double)

  final class Backend($ : BackendScope[Props, Option[Shown]]):
    /** Shows the mark's card inside `panel`, which may share the window with others, on the side away from the pointer
      * so that it never hides the mark.
      */
    def show(keys: Vector[String], pointerX: Double, panel: dom.DOMRect): Callback =
      val width = math.min(480.0, panel.width - 32)
      val left  = if pointerX > (panel.left + panel.right) / 2 then panel.left + 16 else panel.right - 16 - width
      $.setState(Some(Shown(keys, left, width)))

    def hide: Callback = $.setState(None)

    def render(p: Props, s: Option[Shown]): VdomNode =
      s.flatMap(shown => p.detail(shown.keys).map(detail =>
        <.div(
          ^.style     := js.Dynamic.literal("left" -> shown.left, "width" -> shown.width),
          // Above the send panel (z-50).
          ^.className := "pointer-events-none fixed bottom-4 z-[70] max-h-[70vh] space-y-1 overflow-hidden rounded-md border border-border bg-card p-3 text-xs shadow-lg",
          detail
        )
      ))

  val Component = ScalaComponent
    .builder[Props]("HoverCard")
    .initialState(Option.empty[Shown])
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .build
