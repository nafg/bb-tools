package subscriptionscore

import subscriptionsource.*

/** Event types put into words, from the descriptions their sources give. */
object Describe:
  /** Each type with its description, indented under the type above it, with how each kind of subject is written and
    * when one ends, and the attributes each type's events carry.
    */
  def eventTypes(types: List[EventType]): String =
    def lines(t: EventType, depth: Int): List[String] =
      val indent  = "  " * depth
      val subject = t.subject.toList.map(k => s"$indent  Subject: ${k.written}." + k.endsWhen.fold("")(e => s" Ends when $e."))
      val attributes =
        if t.attributes.isEmpty then Nil
        else List(s"$indent  Attributes: ${t.attributes.map(a => s"${a.name} (${a.description})").mkString(", ")}.")
      s"$indent${t.name}: ${t.description}" :: subject ++ attributes ++ t.children.flatMap(lines(_, depth + 1))
    types.flatMap(lines(_, 0)).mkString("\n")

  /** What a thread subscribed with `selection` to a subject of `kind` will hear about. */
  def promise(catalog: Catalog, kind: EventType, selection: Selection): String =
    val when     = selection.types.map(t => catalog.get(t).fold(t)(_.description)).mkString("; when ")
    val filtered = selection.filters.keys.toList.sorted.map(k => s" Of $k events, only those that pass the filter given for it are sent.")
    val ends     = kind.subject.flatMap(_.endsWhen).fold("")(e => s" The subscription ends when $e.")
    s"This thread will get a message when $when.${filtered.mkString}$ends"
