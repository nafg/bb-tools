package billing

import billingcore.*
import munit.FunSuite

import scala.concurrent.Future
import scala.scalajs.js

class SharedToDecideServedTest extends FunSuite:
  private val (thread, other) = ("thr_a", "thr_b")
  private val target          = ZohoTarget("1", "Site", "2", "Coding", "3", "Client")
  private val work            = js.Date.parse("2026-11-02T14:00:00Z").toLong

  private def toDecide(server: TestServer): Future[Vector[SharedBlock]] =
    server(BillingRpc.SharedToDecide(thread)).map(
      _.shared.asInstanceOf[js.Array[js.Any]].toVector.map(b => SharedBlock.decode(WireJs.fromJs(b)).get)
    )

  test("what a thread's time waits on is gone once decided, and a decision made on how it was before is refused") {
    val _      = FakeZoho()
    val server = TestServer(Vector(Span(thread, work, work + 600_000), Span(other, work, work + 600_000)), target)
    for
      before  <- toDecide(server)
      looked   = before.head
      _       <- server(BillingRpc.Decide(Vector(Decision(looked.key, Some(Allocation.WholeTo(thread)), Some(looked.seen)))))
      after   <- toDecide(server)
      refused <- server(BillingRpc.Decide(Vector(Decision(looked.key, Some(Allocation.WholeTo(other)), Some(looked.seen)))))
                   .transform(r => scala.util.Success(r.failed.toOption.map(_.getMessage)))
    yield
      assertEquals(before.map(_.key.threadIds), Vector(Set(thread, other)))
      assertEquals(after, Vector.empty)
      assert(refused.exists(_.contains("decided differently since you looked at it")), s"it answered: $refused")
  }
