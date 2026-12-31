package reviewcore

import upickle.default.ReadWriter

/** Identifies a piece by its content, so the piece of an amended or rebased commit is known to be the same one. */
opaque type PieceKey = String
object PieceKey:
  given ReadWriter[PieceKey]             = summon[ReadWriter[String]]
  given Ordering[PieceKey]               = Ordering.String
  def apply(text: String): PieceKey      = text
  extension (key: PieceKey) def text: String = key

/** The smallest part of a diff an idea can hold: neighboring changed lines, or a change to a file that isn't lines (`rows` is empty).
  *
  * @param number counts from 1 through the whole diff
  * @param hunk   the index in the file's hunks; 0 for a change that isn't lines
  * @param from   the index of the piece's first row in the hunk
  */
final case class Piece(number: Int, key: PieceKey, path: String, facts: Vector[String], hunk: Int, from: Int, rows: Vector[Row])

object Pieces:
  /** An added stretch longer than this is cut at blank lines, so that parts of a new file can belong to different ideas. */
  private val LongStretch = 40

  /** How long a part of a cut stretch is before the next blank line may end it. */
  private val ShortestPart = 12

  def of(files: Vector[FileDiff]): Vector[Piece] =
    val unnumbered = files.flatMap { file =>
      val lines = for
        (hunk, h)    <- file.hunks.zipWithIndex
        (from, rows) <- stretches(hunk.rows).flatMap(cut)
      yield (file.path, Vector.empty[String], h, from, rows)
      if file.facts.nonEmpty && (lines.isEmpty || !file.facts.forall(Set("new file", "deleted"))) then
        (file.path, file.facts, 0, 0, Vector.empty[Row]) +: lines
      else lines
    }
    val (pieces, _) = unnumbered.zipWithIndex.foldLeft((Vector.empty[Piece], Map.empty[String, Int])) {
      case ((done, seen), ((path, facts, hunk, from, rows), i)) =>
        val content = (path +: facts :++ rows.map(r => s"${if r.kind == RowKind.Added then '+' else '-'}${r.text}")).mkString("\n")
        val earlier = seen.getOrElse(content, 0)
        val key     = PieceKey(Hash.of(s"$content\n$earlier"))
        (done :+ Piece(i + 1, key, path, facts, hunk, from, rows), seen.updated(content, earlier + 1))
    }
    pieces

  /** The runs of changed rows, each with the index of its first row. */
  private def stretches(rows: Vector[Row]): Vector[(Int, Vector[Row])] =
    rows.indices
      .filter(i => rows(i).kind != RowKind.Same && (i == 0 || rows(i - 1).kind == RowKind.Same))
      .map(i => i -> rows.drop(i).takeWhile(_.kind != RowKind.Same))
      .toVector

  private def cut(from: Int, rows: Vector[Row]): Vector[(Int, Vector[Row])] =
    if rows.length <= LongStretch || rows.exists(_.kind != RowKind.Added) then Vector(from -> rows)
    else
      rows.indices.drop(ShortestPart).find(i => rows(i - 1).text.isBlank && !rows(i).text.isBlank && rows.length - i >= ShortestPart) match
        case Some(end) => (from -> rows.take(end)) +: cut(from + end, rows.drop(end))
        case None      => Vector(from -> rows)

  /** The pieces as an agent sees them: enough of each to recognize a change it has just made. */
  def listing(pieces: Vector[Piece]): String =
    pieces
      .foldLeft((Vector.empty[String], "")) { case ((out, last), piece) =>
        val added   = piece.rows.count(_.kind == RowKind.Added)
        val removed = piece.rows.count(_.kind == RowKind.Removed)
        val shown   = piece.rows.find(r => r.kind == RowKind.Added && !r.text.isBlank).orElse(piece.rows.find(!_.text.isBlank))
        val counts  = List(Option.when(added > 0)(s"+$added"), Option.when(removed > 0)(s"-$removed")).flatten.mkString(" ")
        val line =
          if piece.rows.isEmpty then f"${piece.number}%4d  (${piece.facts.mkString(", ")})"
          else f"${piece.number}%4d  $counts%-9s ${shown.fold("(blank lines)")(_.text.trim.take(110))}"
        (if piece.path == last then out :+ line else out :+ piece.path :+ line, piece.path)
      }
      ._1
      .mkString("\n")
