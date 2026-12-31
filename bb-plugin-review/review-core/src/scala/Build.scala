package reviewcore

import upickle.default.ReadWriter

final case class Diagnostic(severity: String, path: String, line: Int, message: String) derives ReadWriter

/** What the build program prints, one JSON object to a line. The last is a `Done` or a `Failed`. */
enum BuildEvent derives ReadWriter:
  /** @param percent of `module`, when the build tool says */
  case Progress(module: String, percent: Option[Int])
  case Found(diagnostic: Diagnostic)
  case Log(line: String)

  /** @param ok        whether everything compiled
    * @param documents how many files the index covers
    */
  case Done(ok: Boolean, documents: Int)
  case Failed(message: String)

/** A name in the code. `line` and the columns count from 0.
  *
  * @param symbol its SemanticDB symbol; empty for a local one
  * @param kind   a letter for its color: t type, p type parameter or alias, o object, m method, v value or field, w variable, a parameter,
  *               l local, k package
  */
final case class Occurrence(line: Int, from: Int, until: Int, symbol: String, defines: Boolean, kind: String) derives ReadWriter

/** The names of one source file.
  *
  * @param md5 of the source the compiler read, in upper-case hex, as SemanticDB has it
  * @param key identifies the names and the path together
  */
final case class IndexedFile(path: String, md5: String, key: String, occurrences: Vector[Occurrence]) derives ReadWriter

object Symbols:
  private val CompanionMethod = """(?:\.apply|\.unapply|#copy|#`<init>`)\((?:\+\d+)?\)\.$""".r
  private val CompanionField  = """(?:\.apply|#copy|#`<init>`)\((?:\+\d+)?\)\.\((\w+)\)$""".r

  /** The class behind the methods a case class gets for free, and the field behind their parameters; any other symbol is itself. */
  def written(symbol: String): String =
    CompanionField.findFirstMatchIn(symbol) match
      case Some(m) => s"${symbol.take(m.start)}#${m.group(1)}."
      case None    => CompanionMethod.replaceFirstIn(symbol, "#")

  /** A symbol as people write it: `a.b.C.method`. */
  def readable(symbol: String): String =
    val parameter = """\((\w+)\)$""".r.findFirstMatchIn(symbol).map(m => s".${m.group(1)}").getOrElse("")
    symbol.replaceAll("""\(.*?\)|[`\[\]]""", "").replace('/', '.').replace('#', '.').stripSuffix(".").stripSuffix(".") + parameter
