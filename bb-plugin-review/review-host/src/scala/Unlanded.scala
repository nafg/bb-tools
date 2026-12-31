package review

import scala.concurrent.{ExecutionContext, Future}

object Unlanded:
  /** Counts for each worktree, in the same order. A folder that git can't read, or that isn't the top of its repository, has none. */
  def count(checkouts: Vector[Calls.Worktree], machine: Runner)(using ExecutionContext): Future[Vector[Calls.Unlanded]] =
    atMost(8, checkouts) { checkout =>
      val git = Git(machine, checkout.folder)
      val counted = for
        top     <- git.topFolder
        base    <- git.first(checkout.base.toList ++ Git.MainNames)
        commits <- git.unlanded(base, "HEAD")
      yield if top == checkout.folder then Calls.Unlanded(commits.length, commits.lastOption.map(_.at)) else Calls.Unlanded(0, None)
      counted.recover { case _: GitFailed => Calls.Unlanded(0, None) }
    }

  /** Up to `count` at the same time; the results are in the order of the items. */
  private def atMost[A, B](count: Int, items: Vector[A])(work: A => Future[B])(using ExecutionContext): Future[Vector[B]] =
    val next = items.zipWithIndex.iterator
    def worker(): Future[Vector[(Int, B)]] =
      if !next.hasNext then Future.successful(Vector.empty)
      else
        val (item, index) = next.next()
        work(item).flatMap(done => worker().map((index, done) +: _))
    Future.sequence(Vector.fill(count)(worker())).map(_.flatten.sortBy(_._1).map(_._2))
