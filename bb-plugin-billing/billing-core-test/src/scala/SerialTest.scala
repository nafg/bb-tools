package billingcore

import munit.FunSuite

import scala.concurrent.{ExecutionContext, Future, Promise}

class SerialTest extends FunSuite:
  given ExecutionContext = munitExecutionContext

  test("a task given while another runs starts only once that one has ended") {
    val serial  = Serial()
    val first   = Promise[Int]()
    var started = false
    val _       = serial(first.future)
    val second  = serial { started = true; Future.successful(2) }
    assert(!started)
    first.success(1)
    second.map { n =>
      assertEquals(n, 2)
      assert(started)
    }
  }

  test("a task that fails does not stop the next one") {
    val serial = Serial()
    val failed = serial(Future.failed[Int](new RuntimeException("Zoho is down")))
    serial(Future.successful(2)).map { n =>
      assertEquals(n, 2)
      assert(failed.value.exists(_.isFailure))
    }
  }
