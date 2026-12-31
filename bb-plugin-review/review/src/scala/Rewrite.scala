package review

import reviewcore.FileDiff

import scala.concurrent.{ExecutionContext, Future}

/** What folding staged changes into a commit gives. Nothing is moved to it yet: it consists of git trees that no branch has.
  *
  * @param head      the last commit of the branch
  * @param staged    the tree of the index, which is also the tree of the last commit afterward
  * @param tree      the commit's new tree
  * @param followers the commits after it, the oldest first, each with its new tree
  */
final case class Rewrite(target: CommitInfo, oldTree: String, head: String, staged: String, tree: String, followers: Vector[(CommitInfo, String)]):
  def changesCode: Boolean = tree != oldTree

/** Changes a commit of a branch in place. The worktree isn't touched, and needn't be clean: the last commit ends up with what is staged. */
object Rewrite:
  /** @param fold whether to put what is staged into the commit; otherwise its code stays as it is */
  def plan(git: Git, base: String, target: String, fold: Boolean)(using ExecutionContext): Future[Rewrite] =
    def refuse(why: String) = Future.failed(Refused(why))
    for
      head <- git.resolve("HEAD").map(_.getOrElse(throw Refused("there are no commits yet")))
      sha  <- git.resolve(target).map(_.getOrElse(throw Refused(s"there is no commit $target")))
      _    <- git.succeeds("merge-base", "--is-ancestor", sha, head).flatMap(in => if in then Future.unit else refuse(s"commit ${sha.take(10)} isn't on this branch"))
      _    <- if !fold then Future.unit else
        git.succeeds("merge-base", "--is-ancestor", sha, base).flatMap(landed => if landed then refuse(s"commit ${sha.take(10)} is already on $base") else Future.unit)
      headTree <- git.treeOf(head)
      staged   <- if fold then git.stagedTree else Future.successful(headTree)
      info     <- git.info(sha)
      oldTree  <- git.treeOf(sha)
      after    <- if sha == head then Future.successful(Vector.empty) else git.infos("--reverse", "--topo-order", s"$sha..$head")
      linear = (info +: after).map(_.sha).zip(after).forall((parent, c) => c.parents == List(parent))
      _ <- if linear || staged == headTree then Future.unit else refuse(s"there is a merge after ${sha.take(10)}, so fold the change in with git")
      tree      <- if staged == headTree then Future.successful(oldTree) else fold_(git, headTree, oldTree, staged, info)
      followers <- after.foldLeft(Future.successful((Vector.empty[(CommitInfo, String)], oldTree, tree))) { (before, commit) =>
        for
          (done, oldBefore, newBefore) <- before
          old <- git.treeOf(commit.sha)
          now <- if staged == headTree then Future.successful(old) else fold_(git, oldBefore, newBefore, old, commit)
        yield (done :+ (commit -> now), old, now)
      }.map(_._1)
      _ <- if followers.lastOption.fold(tree)(_._2) == staged then Future.unit else
        refuse(s"what is staged can't be folded into ${sha.take(10)}: a commit after it changes the same place. Fold it in with git")
    yield Rewrite(info, oldTree, head, staged, tree, followers)

  private def fold_(git: Git, base: String, ours: String, theirs: String, commit: CommitInfo)(using ExecutionContext): Future[String] =
    git.merged(base, ours, theirs).map(_.getOrElse(
      throw Refused(
        s"what is staged can't be folded in without a conflict, in ${commit.sha.take(10)}, \"${commit.subject}\". Nothing was changed. " +
          "If it changes what a later commit made, amend that one. Otherwise fold it in with git (git commit --fixup, then git rebase --autosquash), " +
          "and then list the commit again"
      )
    ))

  def changes(git: Git, rewrite: Rewrite): Future[Vector[FileDiff]] =
    git.between(rewrite.target.parents.headOption.getOrElse(Git.EmptyTree), rewrite.tree)

  /** Makes the new commits and moves the branch to them. Returns the new commit of each old one, the target first. */
  def carryOut(git: Git, rewrite: Rewrite, message: String)(using ExecutionContext): Future[Vector[(CommitInfo, String)]] =
    for
      author <- git.authorOf(rewrite.target.sha)
      first  <- git.commitTree(rewrite.tree, rewrite.target.parents, message, Some(author))
      made <- rewrite.followers.foldLeft(Future.successful(Vector(rewrite.target -> first))) { case (before, (commit, tree)) =>
        before.flatMap { done =>
          val renamed = done.map((old, now) => old.sha -> now).toMap
          for
            author <- git.authorOf(commit.sha)
            now    <- git.commitTree(tree, commit.parents.map(p => renamed.getOrElse(p, p)), commit.message + "\n", Some(author))
          yield done :+ (commit -> now)
        }
      }
      // Fails if the branch has moved in the meantime.
      _ <- git("update-ref", "-m", s"review: amend ${rewrite.target.sha.take(10)}", "HEAD", made.last._2, rewrite.head)
    yield made
