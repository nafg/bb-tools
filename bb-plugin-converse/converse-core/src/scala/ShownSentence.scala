package conversecore

/** Where a sentence of a reply is in the text of the page that shows it. */
object ShownSentence:
  /** The span of `page` that shows `sentence`, from its first character to
    * just past its last: the first at or after `from`, else the first anywhere.
    * Only letters and digits are compared, case set aside, so punctuation,
    * spacing and quotation marks the page renders differently do not matter.
    * None when the page does not show it.
    */
  def find(page: String, sentence: String, from: Int): Option[(Int, Int)] =
    val (pageKey, pageAt) = key(page)
    val (sentenceKey, _)  = key(sentence)
    if sentenceKey.isEmpty then None
    else
      val fromKey = pageAt.indexWhere(_ >= from) match
        case -1 => pageKey.length
        case at => at
      val found = pageKey.indexOf(sentenceKey, fromKey) match
        case -1 => pageKey.indexOf(sentenceKey)
        case at => at
      Option.when(found >= 0)((pageAt(found), pageAt(found + sentenceKey.length - 1) + 1))

  /** `text`'s letters and digits in lower case, and where each is in `text`. */
  private def key(text: String): (String, Array[Int]) =
    val kept = text.indices.filter(i => text(i).isLetterOrDigit).toArray
    (kept.map(i => text(i).toLower).mkString, kept)
