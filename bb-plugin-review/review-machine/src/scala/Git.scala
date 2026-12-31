package review

import reviewcore.{Diff, FileDiff}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

final class GitFailed(message: String) extends Exception(message)

/** @param at when it was committed, in ISO form */
final case class CommitInfo(sha: String, author: String, at: String, parents: List[String], message: String):
  def subject: String = message.linesIterator.nextOption().getOrElse("")

final case class Author(name: String, email: String, date: String)

/** Git in one folder: a worktree, or a repository's common git folder for what needs no worktree. */
final class Git(machine: Runner, val folder: String)(using ExecutionContext):
  private def run(args: Seq[String], stdin: String = "", env: Map[String, String] = Map.empty): Future[Ran] =
    machine.run("git", Seq("-C", folder) ++ args, stdin, env)

  def succeeds(args: String*): Future[Boolean] = run(args).map(_.code == 0)

  private def ok(args: Seq[String], stdin: String = "", env: Map[String, String] = Map.empty): Future[Ran] = run(args, stdin, env).map { r =>
    if r.code == 0 then r else throw GitFailed(s"git ${args.head} failed: ${if r.err.isBlank then r.text.trim else r.err.trim}")
  }

  def apply(args: String*): Future[String] = ok(args).map(_.text)

  def commonFolder: Future[String]                 = apply("rev-parse", "--path-format=absolute", "--git-common-dir").map(_.trim)
  def topFolder: Future[String]                    = apply("rev-parse", "--show-toplevel").map(_.trim)
  def resolve(revision: String): Future[Option[String]] =
    run(Seq("rev-parse", "--verify", "--quiet", s"$revision^{commit}")).map(r => Option.when(r.code == 0)(r.text.trim))

  /** The first of the names that is a commit here; HEAD if none is. */
  def first(names: List[String]): Future[String] = names match
    case Nil          => Future.successful("HEAD")
    case name :: more => resolve(name).flatMap(found => if found.isDefined then Future.successful(name) else first(more))

  /** The tree the index would commit. */
  def stagedTree: Future[String] = apply("write-tree").map(_.trim)

  def staged(against: String): Future[Vector[FileDiff]] =
    apply("diff" :: "--cached" :: Diff.GitOptions ::: List(against)*).map(Diff.parse)

  def between(before: String, after: String): Future[Vector[FileDiff]] =
    apply("diff" :: Diff.GitOptions ::: List(before, after)*).map(Diff.parse)

  def treeOf(revision: String): Future[String] = apply("rev-parse", "--verify", s"$revision^{tree}").map(_.trim)

  /** The tree `ours` with the changes that lead from `base` to `theirs`, all trees; None if they conflict. */
  def merged(base: String, ours: String, theirs: String): Future[Option[String]] =
    if ours == base then Future.successful(Some(theirs))
    else if theirs == base then Future.successful(Some(ours))
    else
      run(Seq("merge-tree", "--write-tree", "--no-messages", s"--merge-base=$base", ours, theirs)).map { r =>
        r.code match
          case 0 => Some(r.text.trim)
          case 1 => None
          case _ => throw GitFailed(s"git merge-tree failed: ${r.err.trim}")
      }

  /** The trailer lines at the end of a commit's message. */
  def trailers(sha: String): Future[Vector[String]] =
    apply("show", "-s", "--format=%(trailers:only,unfold)", sha).map(_.linesIterator.filter(_.nonEmpty).toVector)

  /** Makes a commit without checking it out or moving a branch to it.
    *
    * @param author the user, now, if there is none
    */
  def commitTree(tree: String, parents: List[String], message: String, author: Option[Author]): Future[String] =
    val env = author.fold(Map.empty)(a => Map("GIT_AUTHOR_NAME" -> a.name, "GIT_AUTHOR_EMAIL" -> a.email, "GIT_AUTHOR_DATE" -> a.date))
    ok(Seq("commit-tree", tree) ++ parents.flatMap(p => List("-p", p)) ++ Seq("-F", "-"), message, env).map(_.text.trim)

  def authorOf(sha: String): Future[Author] = apply("show", "-s", "--format=%an%x00%ae%x00%aI", sha).map { text =>
    val Array(name, email, date) = text.trim.split("\u0000", 3): @unchecked
    Author(name, email, date)
  }

  /** What a commit changed; for a merge, compared to its first parent. */
  def changes(sha: String): Future[Vector[FileDiff]] =
    apply("show" :: "--format=" :: "--diff-merges=first-parent" :: Diff.GitOptions ::: List(sha)*).map(Diff.parse)

  def infos(revisions: String*): Future[Vector[CommitInfo]] =
    apply("log" +: "--format=%H%x00%an%x00%cI%x00%P%x00%B%x1e" +: revisions*).map(_.split('\u001e').toVector.map(_.stripPrefix("\n")).filter(_.nonEmpty).map { entry =>
      val Array(sha, author, at, parents, message) = entry.split("\u0000", 5): @unchecked
      CommitInfo(sha, author, at, parents.split(' ').toList.filter(_.nonEmpty), message.trim)
    })

  def info(sha: String): Future[CommitInfo] = infos("-1", sha).map(_.head)

  def commit(message: String): Future[Unit] = ok(Seq("commit", "--quiet", "--file=-", "--cleanup=verbatim"), message).map(_ => ())

  /** The files of a commit, each with the id git gives its content. */
  def filesOf(sha: String): Future[Map[String, String]] =
    apply("ls-tree", "-r", "-z", sha).map(_.split('\u0000').filter(_.nonEmpty).map { entry =>
      val Array(about, path) = entry.split("\t", 2): @unchecked
      path -> about.split(' ')(2)
    }.toMap)

  /** Whether the worktree has exactly the commit checked out, apart from files git doesn't track. */
  def isAt(sha: String): Future[Boolean] =
    for
      head  <- resolve("HEAD")
      clean <- succeeds("diff", "--quiet", sha)
    yield head.contains(sha) && clean

  /** The text of each file in the commit, for those that are in it. */
  def texts(sha: String, files: Seq[String]): Future[Map[String, String]] =
    if files.isEmpty then Future.successful(Map.empty)
    else
      ok(Seq("cat-file", "--batch"), files.map(f => s"$sha:$f\n").mkString).map { r =>
        // Each answer is a line `<object> <type> <size>` with the content and a line end after it, or a line that ends in ` missing`.
        def read(rest: List[String], at: Int, done: Map[String, String]): Map[String, String] = rest match
          case Nil => done
          case file :: more =>
            val end    = r.out.indexOf("\n", at).asInstanceOf[Int]
            val header = r.out.applyDynamic("toString")("utf8", at, end).asInstanceOf[String]
            header.split(' ') match
              case Array(_, "blob", size) =>
                val until = end + 1 + size.toInt
                read(more, until + 1, done.updated(file, r.out.applyDynamic("toString")("utf8", end + 1, until).asInstanceOf[String]))
              case _ => read(more, end + 1, done)
        read(files.toList, 0, Map.empty)
      }

  /** The main branch, here and as last fetched from each remote. A worktree's own base may be a copy that was fetched long ago. */
  private def mainBranches: Future[List[String]] =
    apply("for-each-ref" :: "--format=%(refname)" :: Git.MainNames.flatMap(name => List(s"refs/heads/$name", s"refs/remotes/*/$name"))*).map(_.linesIterator.toList)

  /** The commits that lead to `head` and haven't landed, the oldest first: those that are neither on `base`, the branch they are going to, nor
    * on a main branch. At most the last 300.
    */
  def unlanded(base: String, head: String): Future[Vector[CommitInfo]] =
    mainBranches.flatMap(main => infos("--reverse" :: "--max-count=300" :: head :: "--not" :: base :: main*))

  /** The ids of the last 5000 commits on `base` and the main branches. */
  def landed(base: String): Future[Set[String]] =
    mainBranches.flatMap(main => apply("rev-list" :: "--max-count=5000" :: base :: main*)).map(_.linesIterator.toSet)

object Git:
  val MainNames = List("master", "main")

  /** The tree with nothing in it, which a repository's first commit is compared to. */
  val EmptyTree = "4b825dc642cb6eb9a060e54bf8d69288fbee4904"
