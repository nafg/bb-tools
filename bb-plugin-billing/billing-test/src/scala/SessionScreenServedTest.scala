package billing

import billingcore.*
import munit.FunSuite

import scala.scalajs.js

class SessionScreenServedTest extends FunSuite:
  private val work   = js.Date.parse("2026-11-02T14:00:00Z").toLong
  private val target = ZohoTarget("1", "Site", "2", "Coding", "3", "Client")

  for (method, lost) <- Vector("agentSpans" -> "the agents' turns that hold a session together", "signals" -> "what shows who was where") do
    test(s"the Sessions tab says so when the recorder does not give $lost, instead of showing sessions without them") {
      val _ = FakeZoho()
      TestServer(Vector(Span("thr_a", work, work + 600_000)), target, failing = Set(method))(BillingRpc.SessionScreen(None))
        .transform(result => scala.util.Success(result.failed.toOption))
        .map(why => assert(why.exists(_.getMessage.contains(s"$method timed out")), s"it answered: $why"))
    }
