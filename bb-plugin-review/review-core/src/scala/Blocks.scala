package reviewcore

import upickle.default.ReadWriter

/** A row of a block. `mine` is false for a changed line that belongs to another idea and is shown only as context. */
final case class BlockRow(row: Row, mine: Boolean) derives ReadWriter

/** What the page shows, and the reviewer ticks, as one thing: the neighboring pieces of one idea in one file.
  *
  * @param key identifies the block by its changed lines alone, so its tick outlives a change to anything else in the commit
  */
final case class Block(key: String, path: String, facts: Vector[String], heading: String, pieces: Vector[PieceKey], rows: Vector[BlockRow])
    derives ReadWriter

object Blocks:
  private val Context = 5

  /** The blocks of the pieces, in the order the pieces are given. */
  def of(files: Vector[FileDiff], pieces: Vector[Piece]): Vector[Block] =
    val hunks  = files.map(f => f.path -> f.hunks).toMap
    val places = pieces.map(p => (p.path, p.rows.isEmpty, p.hunk)).distinct
    places.flatMap { place =>
      val here = pieces.filter(p => (p.path, p.rows.isEmpty, p.hunk) == place)
      if here.head.rows.isEmpty then here.map(p => Block(keyOf(Vector(p)), p.path, p.facts, "", Vector(p.key), Vector.empty))
      else
        val hunk = hunks(here.head.path)(here.head.hunk)
        clusters(here.sortBy(_.from)).map { cluster =>
          val start = (cluster.head.from - Context).max(0)
          val end   = (cluster.last.from + cluster.last.rows.length + Context).min(hunk.rows.length)
          val rows = (start until end).toVector.map { i =>
            val row = hunk.rows(i)
            BlockRow(row, row.kind == RowKind.Same || cluster.exists(p => i >= p.from && i < p.from + p.rows.length))
          }
          Block(keyOf(cluster), cluster.head.path, Vector.empty, hunk.heading, cluster.map(_.key), rows)
        }
    }

  private def keyOf(pieces: Vector[Piece]) = Hash.of(pieces.map(_.key.text).mkString("\n"))

  /** Splits pieces where the rows between two of them are more than their contexts would show. */
  private def clusters(pieces: Vector[Piece]): Vector[Vector[Piece]] =
    pieces.foldLeft(Vector.empty[Vector[Piece]]) { (out, piece) =>
      out.lastOption match
        case Some(open) if piece.from - (open.last.from + open.last.rows.length) <= 2 * Context => out.init :+ (open :+ piece)
        case _                                                                                  => out :+ Vector(piece)
    }
