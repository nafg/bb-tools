package reviewcore

import upickle.default.ReadWriter

enum RowKind derives ReadWriter:
  case Same, Added, Removed

/** A line of a diff, with its 1-based number in the old and the new file where it is in them. */
final case class Row(kind: RowKind, old: Option[Int], now: Option[Int], text: String) derives ReadWriter

/** One `@@` section. `heading` is what git prints after the second `@@`. */
final case class Hunk(heading: String, rows: Vector[Row]) derives ReadWriter

/** One file of a diff. `facts` are the changes that aren't lines, such as `renamed from a.txt` or `binary file`. */
final case class FileDiff(path: String, facts: Vector[String], hunks: Vector[Hunk]) derives ReadWriter

object Diff:
  /** The arguments, after `git diff` or `git show --format=`, that print what [[parse]] reads. */
  val GitOptions: List[String] =
    List("--no-color", "--no-ext-diff", "--no-textconv", "-M", "-U5", "--src-prefix=a/", "--dst-prefix=b/")

  private val HunkHeader = """@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@ ?(.*)""".r

  def parse(patch: String): Vector[FileDiff] =
    val lines  = patch.split("\n", -1).toVector
    val starts = lines.indices.filter(i => lines(i).startsWith("diff --git "))
    starts.zipWithIndex.map { (start, i) =>
      parseFile(lines.slice(start, starts.lift(i + 1).getOrElse(lines.length)))
    }.toVector

  private def parseFile(lines: Vector[String]): FileDiff =
    val (header, body) = lines.span(!_.startsWith("@@ "))
    def after(prefix: String): Option[String] = header.collectFirst { case l if l.startsWith(prefix) => l.drop(prefix.length) }
    def side(marker: String, prefix: String) = after(marker).map(p => unquote(p.stripSuffix("\t"))).filter(_ != "/dev/null").map(_.stripPrefix(prefix))
    val renamedTo = after("rename to ").orElse(after("copy to ")).map(unquote)
    val path = side("+++ ", "b/").orElse(renamedTo).orElse(side("--- ", "a/")).getOrElse {
      // Neither name line is there for an empty file, a change of mode or a binary file: `diff --git a/P b/P`, the same P twice.
      val names = header.head.stripPrefix("diff --git ")
      unquote(names.drop(names.length / 2 + 1)).stripPrefix("b/")
    }
    val facts = Vector(
      after("rename from ").map(p => s"renamed from ${unquote(p)}"),
      after("copy from ").map(p => s"copied from ${unquote(p)}"),
      after("new file mode ").map(m => if m == "100755" then "new file, executable" else "new file"),
      after("deleted file mode ").map(_ => "deleted"),
      after("new mode ").map(m => s"mode changed to $m"),
      header.find(_.startsWith("Binary files ")).map(_ => "binary file")
    ).flatten
    FileDiff(path, facts, parseHunks(body))

  private def parseHunks(lines: Vector[String]): Vector[Hunk] =
    if lines.isEmpty then Vector.empty
    else
      val HunkHeader(old, now, heading) = lines.head: @unchecked
      val (body, rest)                  = lines.tail.span(!_.startsWith("@@ "))
      val (rows, _, _) = body.foldLeft((Vector.empty[Row], old.toInt, now.toInt)) { case ((rows, o, n), line) =>
        line.headOption match
          case Some('+') => (rows :+ Row(RowKind.Added, None, Some(n), line.tail), o, n + 1)
          case Some('-') => (rows :+ Row(RowKind.Removed, Some(o), None, line.tail), o + 1, n)
          case Some(' ') => (rows :+ Row(RowKind.Same, Some(o), Some(n), line.tail), o + 1, n + 1)
          case _         => (rows, o, n)
      }
      Hunk(heading, rows) +: parseHunks(rest)

  /** Git puts a path with unusual characters in quotes, with escapes and octal bytes. */
  private def unquote(path: String): String =
    if !(path.length > 1 && path.startsWith("\"") && path.endsWith("\"")) then path
    else
      val bytes = Array.newBuilder[Byte]
      def read(rest: String): Unit =
        if rest.nonEmpty then
          if rest.head != '\\' then
            val plain = rest.takeWhile(_ != '\\')
            bytes ++= plain.getBytes("UTF-8")
            read(rest.drop(plain.length))
          else if rest(1).isDigit then
            bytes += Integer.parseInt(rest.slice(1, 4), 8).toByte
            read(rest.drop(4))
          else
            bytes += (rest(1) match
              case 't' => '\t'
              case 'n' => '\n'
              case c   => c
            ).toByte
            read(rest.drop(2))
      read(path.slice(1, path.length - 1))
      String(bytes.result(), "UTF-8")
