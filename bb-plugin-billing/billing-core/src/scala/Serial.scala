package billingcore

import scala.concurrent.{ExecutionContext, Future}
import scala.util.Success

/** Runs tasks one at a time, in the order they are given: each starts once the one given before it has ended, whether
  * that one succeeded or failed.
  */
final class Serial(using ExecutionContext):
  private var last: Future[Unit] = Future.unit

  def apply[A](task: => Future[A]): Future[A] =
    synchronized {
      val run = last.transformWith(_ => task)
      last = run.transform(_ => Success(()))
      run
    }
