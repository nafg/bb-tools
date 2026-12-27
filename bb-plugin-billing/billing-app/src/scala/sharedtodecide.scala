package billingapp

import billingcore.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import org.scalajs.dom

import scala.scalajs.js

/** The shared stretches that a thread's time waits on, shown where the thread's conversation is (the `billing-shared`
  * message directive) rather than on the Billing page: each one that stops the unbilled time of the thread, and of the
  * threads under it that bill with it, from being sent. One area of shared time is open at a time, on the timeline the
  * Sessions tab decides them on, and deciding there decides them for good. It reads them again whenever billing
  * changes, so what it shows is never older than the last change it was told of; a decision made on what it showed
  * before is refused if the stretch was decided otherwise since.
  */
object SharedToDecideView:
  final case class State(
    /** The stretches still to decide, as last read; none until the first read ends. */
    toDecide: Option[Vector[SharedBlock]],
    /** Every one there was to decide since it was first shown, so the progress counts the ones decided here. */
    everSeen: Set[BlockKey],
    /** The session holding the area open, as last read. */
    screen: Option[SessionsView.Screen],
    /** A moment of the stretch the open area was opened at. */
    at: Option[Long],
    /** Whether the area is shown, or only how many are left. */
    open: Boolean,
    /** Whether a decision is being saved. */
    saving: Boolean,
    error: Option[String])

  /** The room the widened card leaves at the edge of what the conversation's column sits in. */
  private val GutterPx = 16

  /** How much of the right of the thread's pane bb's side panel (Changes, Child threads…) takes when it is shown over
    * the conversation: 18rem wide, with 0.75rem around it.
    */
  private val SidePanelPx = 300

  final class Backend($ : BackendScope[SharedToDecideProps, State]):
    /** The card. While the timeline is open it reaches past the conversation's column: left as far as what the column
      * sits in leaves room for, and right up to where bb's side panel would be, so it never goes under the panel. So
      * more of the timeline's columns are in view at once.
      */
    private val card = Ref[dom.html.Element]

    /** Watches the pane and the card for a change of size, to widen it again. */
    private var watching: Option[js.Dynamic] = None

    /** The elements around `el`, nearest first. */
    private def around(el: dom.Element): Vector[dom.Element] =
      Iterator.iterate(el.parentNode)(_.parentNode).takeWhile(_ != null).collect { case e: dom.Element => e }.toVector

    /** The thread's pane: the nearest element around `el` that scrolls up and down. */
    private def pane(el: dom.Element): Option[dom.Element] =
      around(el).find(e => Set("auto", "scroll")(dom.window.getComputedStyle(e).overflowY))

    /** The conversation's column, the outermost element inside the pane that limits its own width, and what it sits in.
      */
    private def column(el: dom.Element): Option[(dom.Element, dom.Element)] =
      pane(el).flatMap { pn =>
        val inside = around(el).takeWhile(_ != pn)
        inside.reverse.find(e => dom.window.getComputedStyle(e).maxWidth != "none").map(c => (c, c.parentNode.asInstanceOf[dom.Element]))
      }

    /** The inside of `e`, within its border and padding: left and right. */
    private def contentBox(e: dom.Element): (Double, Double) =
      val (r, cs) = (e.getBoundingClientRect(), dom.window.getComputedStyle(e))
      def px(v: String) = v.stripSuffix("px").toDoubleOption.getOrElse(0.0)
      val left        = r.left + e.clientLeft
      (left + px(cs.paddingLeft), left + e.clientWidth - px(cs.paddingRight))

    /** Widens the card while the timeline is open, else puts it back in the column. */
    def widen: Callback =
      $.state.flatMap(s => card.foreach { el =>
        def margin(v: String) = -v.stripSuffix("px").toDoubleOption.getOrElse(0.0)
        val (nowLeft, nowRight) = (margin(el.style.marginLeft), margin(el.style.marginRight))
        val r                   = el.getBoundingClientRect()
        val (left, right)       = (r.left + nowLeft, r.right - nowRight)
        val (byLeft, byRight)   = column(el).filter(_ => s.open && s.toDecide.exists(_.nonEmpty)).fold((0.0, 0.0)) { (col, frame) =>
          val panel = pane(el).fold(contentBox(col)._2)(pn => pn.getBoundingClientRect().left + pn.clientWidth - SidePanelPx - GutterPx)
          (
            math.max(0.0, math.floor(left - contentBox(frame)._1) - GutterPx),
            math.max(0.0, math.floor(math.max(contentBox(col)._2, panel) - right))
          )
        }
        def set(by: Double) = if by == 0 then "" else s"${-by}px"
        if byLeft != nowLeft then el.style.marginLeft = set(byLeft)
        if byRight != nowRight then el.style.marginRight = set(byRight)
      })

    def watch: Callback =
      card.foreach { el =>
        val observer = js.Dynamic.newInstance(js.Dynamic.global.ResizeObserver)((_: js.Any) => widen.runNow())
        pane(el).foreach(observer.observe(_))
        observer.observe(el)
        watching = Some(observer)
      }

    def unwatch: Callback = Callback(watching.foreach(_.disconnect())) >> Callback { watching = None }

    /** Reads what is left to decide, then the session of the area to show: the one open while it still has some, else
      * the first.
      */
    def load: Callback =
      $.props.flatMap { p =>
        Callback.future(
          rpc(p.call, BillingRpc.SharedToDecide(p.threadId))
            .map(r => r.shared.toVector.map(b => SharedBlock.decode(WireJs.fromJs(b)).getOrElse(sys.error("a shared stretch could not be read"))))
            .map(blocks =>
              $.modState(
                st => st.copy(
                  toDecide = Some(blocks),
                  everSeen = st.everSeen ++ blocks.map(_.key),
                  at = st.at.filter(at => blocks.exists(b => b.start <= at && at < b.end)).orElse(blocks.headOption.map(_.start)),
                  error = None
                ),
                readScreen
              )
            )
            .recover { case e => $.modState(_.copy(error = Some(errorMessage(e)))) }
        )
      }

    private def readScreen: Callback =
      $.props.zip($.state).flatMap { (p, s) =>
        s.at.fold($.modState(_.copy(screen = None)))(at =>
          Callback.future(
            rpc(p.call, BillingRpc.SessionScreen(Some(at)))
              .map(r => $.modState(_.copy(screen = Some(SessionsView.Screen.read(r)))))
              .recover { case e => $.modState(_.copy(error = Some(errorMessage(e)))) }
          )
        )
      }

    /** Reads again when a change touches the thread or anything the open area shows. */
    def onEvents(events: Vector[BillingEvent]): Callback =
      $.props.zip($.state).flatMap { (p, s) =>
        val cs    = events.collect { case BillingEvent.Changed(cs) => cs }.flatten
        val reads = s.screen.map(_.inputs).getOrElse(Inputs(Set.empty, Set.empty))
        load.when_(cs.nonEmpty && reads.copy(threadIds = reads.threadIds + p.threadId).affectedByAny(cs))
      }

    private def decide(decisions: Vector[Decision]): Callback =
      $.props.flatMap { p =>
        $.modState(_.copy(saving = true, error = None)) >>
          Callback.future(
            rpc(p.call, BillingRpc.Decide(decisions))
              .map(_ => None).recover { case e => Some(errorMessage(e)) }
              .map(failed => $.modState(_.copy(saving = false, error = failed), load))
          )
      }

    private def summary(left: Vector[SharedBlock]): String =
      if left.isEmpty then "Nothing shared is left to decide: this thread's time can be billed."
      else
        s"${counted(left.length, "shared stretch")} (${Durations.short(left.map(_.undecidedMs).sum)}) to decide before this thread's time can be billed."

    def render(p: SharedToDecideProps, s: State): VdomElement =
      val left = s.toDecide.getOrElse(Vector.empty)
      <.div.withRef(card)(
        ^.className := "my-2 space-y-2 rounded-lg border border-border bg-card p-3 text-xs",
        <.div(
          ^.className := "flex flex-wrap items-center gap-2",
          <.span(^.className := "font-medium", s.toDecide.fold("Reading the shared stretches…")(summary)),
          <.button(
            ^.`type`    := "button",
            ^.className := buttonClass,
            ^.onClick --> $.modState(_.copy(open = true)),
            "Decide them here"
          ).when(left.nonEmpty && !s.open)
        ),
        s.error.filter(_ => !s.open).map(e => banner("error", e)),
        (for
          screen <- s.screen
          at     <- s.at
          if s.open && left.nonEmpty
          view   <- area(p, s, screen, at, left)
        yield view).whenDefined
      )

    /** The area of shared time holding `at`, on its timeline: only the stretches this thread waits on, or did since it
      * was first shown, so neither the other stretches of the session nor the threads only they share take room.
      */
    private def area(p: SharedToDecideProps, s: State, screen: SessionsView.Screen, at: Long, left: Vector[SharedBlock]): Option[VdomNode] =
      val runs = SharedRun.of(screen.shared.filter(b => s.everSeen(b.key)))
      OverlapArea.group(runs)(_.start, _.end).find(_.exists(_.covers(at))).map { area =>
        val (said, present) = screen.evidence(area.flatMap(_.threadIds).toSet)
        val elsewhere       = left.filterNot(b => area.exists(_.covers(b.start)))
        val next            = elsewhere.find(_.start > at).orElse(elsewhere.headOption)
        <.div(
          ^.className := "flex max-h-[75vh] flex-col",
          OverlapAreaView.Component.withKey(area.head.start.toString)(OverlapAreaView.Props(
            shared = area,
            openAt = Some(at),
            progress = OverlapAreaView.Progress(
              s.everSeen.size - left.length,
              s.everSeen.size,
              left.map(_.undecidedMs).sum,
              "this thread waits on"
            ),
            nextArea = next.map(b => $.modState(_.copy(at = Some(b.start)), readScreen)),
            title = screen.title,
            signals = screen.signals,
            said = said,
            present = present,
            timeZone = screen.timeZone,
            busy = s.saving,
            error = s.error,
            decide = (run, next) => decide(run.decide(next)),
            openThread = t => Callback(p.openThread(t)),
            close = $.modState(_.copy(open = false)),
            modal = false
          ))
        )
      }

  val Component = ScalaComponent
    .builder[SharedToDecideProps]("SharedToDecideView")
    .initialState(State(None, Set.empty, None, None, open = false, saving = false, error = None))
    .backend(new Backend(_))
    .render($ => $.backend.render($.props, $.state))
    .componentDidMount(x => x.backend.load >> x.backend.watch)
    .componentDidUpdate(x => x.backend.widen >> x.backend.onEvents(arrived(x.prevProps.events, x.currentProps.events)))
    .componentWillUnmount(_.backend.unwatch)
    .build
