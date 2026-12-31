package reviewcore

object Message:
  private val Width = 72

  /** The most file names a line of the map lists before it says how many more there are. */
  private val NamedFiles = 4

  /** The commit message that says what the explanation does: its parts in order, then a map with an entry for each idea. */
  def of(explanation: Explanation, pieces: Vector[Piece], trailers: Vector[String]): String =
    val paths = pieces.map(p => p.key -> p.path).toMap
    val map = explanation.ideas.map { idea =>
      val files = idea.changes.flatMap(paths.get).map(_.split('/').last).distinct
      val more  = files.length - NamedFiles
      val named = files.take(NamedFiles).mkString(", ") + (if more > 0 then s" and $more more" else "")
      wrap(s"${idea.short.stripSuffix(".")} ($named).", "- ", "  ")
    }
    Vector(
      Vector(explanation.summary),
      paragraphs(explanation.problem),
      paragraphs(explanation.solution),
      Vector(map.mkString("\n")),
      explanation.beforeLanding.toVector.flatMap(t => paragraphs(s"Before this lands: $t")),
      explanation.releaseNotes.toVector.flatMap(t => paragraphs(s"Release notes: $t")),
      Vector(trailers.mkString("\n"))
    ).flatten.filterNot(_.isEmpty).mkString("\n\n") + "\n"

  private def paragraphs(text: String): Vector[String] =
    text.split("\n\\s*\n").toVector.map(p => wrap(p, "", "")).filter(_.nonEmpty)

  /** Lines that start like a list, or are indented, stay lines of their own. */
  private def wrap(text: String, first: String, others: String): String =
    val joined = text.trim.linesIterator.foldLeft(Vector.empty[String]) { (out, line) =>
      if out.isEmpty || line.matches("""(\s{2,}|\s*[-*] ).*""") then out :+ line else out.init :+ s"${out.last} ${line.trim}"
    }
    joined.zipWithIndex.map { (line, i) =>
      val indent = line.takeWhile(_ == ' ') + (if line.trim.matches("[-*] .*") then "  " else "")
      val lead   = if i == 0 then first else others
      line.trim.split(" +").foldLeft(Vector(lead + line.takeWhile(_ == ' '))) { (out, word) =>
        val current = out.last
        if current.isBlank || current == first then out.init :+ current + word
        else if current.length + 1 + word.length <= Width then out.init :+ s"$current $word"
        else out :+ others + indent + word
      }.mkString("\n")
    }.mkString("\n")
