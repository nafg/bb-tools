package review

import reviewcore.{Diff, FileDiff}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

final class GitFailed(message: String) extends Exception(message)

/** @param at when it was committed, in ISO form */
final case class CommitInfo(sha: String, author: String, at: String, parents: List[String], message: String):
  def subject: String = message.linesIterator.nextOption().getOrElse("")

/** Git in one folder: a worktree, or a repository's common git folder for what needs no worktree. */
final class Git(val folder: String)(using ExecutionContext):
  private def run(args: Seq[String], stdin: String = ""): Future[Ran] = Programs.run("git", Seq("-C", folder) ++ args, stdin)

  def succeeds(args: String*): Future[Boolean] = run(args).map(_.code == 0)

  private def ok(args: Seq[String], stdin: String = ""): Future[Ran] = run(args, stdin).map { r =>
    if r.code == 0 then r else throw GitFailed(s"git ${args.head} failed: ${if r.err.isBlank then r.text.trim else r.err.trim}")
  }

  def apply(args: String*): Future[String] = ok(args).map(_.text)

  def commonFolder: Future[String]                 = apply("rev-parse", "--path-format=absolute", "--git-common-dir").map(_.trim)
  def topFolder: Future[String]                    = apply("rev-parse", "--show-toplevel").map(_.trim)
  def resolve(revision: String): Future[Option[String]] =
    run(Seq("rev-parse", "--verify", "--quiet", s"$revision^{commit}")).map(r => Option.when(r.code == 0)(r.text.trim))

  /** The tree the index would commit. */
  def stagedTree: Future[String] = apply("write-tree").map(_.trim)

  def staged(against: String): Future[Vector[FileDiff]] =
    apply("diff" :: "--cached" :: Diff.GitOptions ::: List(against)*).map(Diff.parse)

  /** What a commit changed; for a merge, compared to its first parent. */
  def changes(sha: String): Future[Vector[FileDiff]] =
    apply("show" :: "--format=" :: "--diff-merges=first-parent" :: Diff.GitOptions ::: List(sha)*).map(Diff.parse)

  def infos(revisions: String*): Future[Vector[CommitInfo]] =
    apply("log" +: "--format=%H%x00%an%x00%cI%x00%P%x00%B%x1e" +: revisions*).map(_.split('\u001e').toVector.map(_.stripPrefix("\n")).filter(_.nonEmpty).map { entry =>
      val Array(sha, author, at, parents, message) = entry.split("\u0000", 5): @unchecked
      CommitInfo(sha, author, at, parents.split(' ').toList.filter(_.nonEmpty), message.trim)
    })

  def info(sha: String): Future[CommitInfo] = infos("-1", sha).map(_.head)

  def commit(message: String, amend: Boolean): Future[Unit] =
    ok(Seq("commit", "--quiet", "--file=-", "--cleanup=verbatim") ++ Option.when(amend)("--amend"), message).map(_ => ())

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

object Git:
  /** The tree with nothing in it, which a repository's first commit is compared to. */
  val EmptyTree = "4b825dc642cb6eb9a060e54bf8d69288fbee4904"
