package billingapp

import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*

import scala.scalajs.js

/** How long it has been on the page, counting up: `42s`, or `3:07` from a minute on. */
object RunningTime:
  final case class State(began: Double, now: Double)

  final class Backend($ : BackendScope[Unit, State]):
    private var ticker: Option[js.timers.SetIntervalHandle] = None

    def start: Callback =
      Callback { ticker = Some(js.timers.setInterval(1000)($.modState(_.copy(now = js.Date.now())).runNow())) }
    def stop: Callback = Callback(ticker.foreach(js.timers.clearInterval))

  val Component = ScalaComponent
    .builder[Unit]("RunningTime")
    .initialStateCallback(CallbackTo(js.Date.now()).map(now => State(now, now)))
    .backend(new Backend(_))
    .render_S { s =>
      val secs = math.max(0, ((s.now - s.began) / 1000).toInt)
      <.span(^.className := "tabular-nums", if secs < 60 then s"${secs}s" else f"${secs / 60}:${secs % 60}%02d")
    }
    .componentDidMount(_.backend.start)
    .componentWillUnmount(_.backend.stop)
    .build
