package billingcore

import munit.FunSuite

import scala.concurrent.{Await, ExecutionContext, Future, Promise}
import scala.concurrent.duration.*

class SerialTest extends FunSuite:
  given ExecutionContext = ExecutionContext.global

  test("a task given while another runs starts only once that one has ended") {
    val serial  = Serial()
    val first   = Promise[Int]()
    var started = false
    val _       = serial(first.future)
    val second  = serial { started = true; Future.successful(2) }
    assert(!started)
    first.success(1)
    assertEquals(Await.result(second, 5.seconds), 2)
    assert(started)
  }

  test("a task that fails does not stop the next one") {
    val serial = Serial()
    val failed = serial(Future.failed[Int](new RuntimeException("Zoho is down")))
    val next   = serial(Future.successful(2))
    assertEquals(Await.result(next, 5.seconds), 2)
    assert(failed.value.exists(_.isFailure))
  }
