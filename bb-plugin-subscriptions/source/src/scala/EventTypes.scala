package subscriptionsource

import upickle.default.*

/** A kind of event, named general to specific with dots as CloudEvents names its types: `github.pull_request.ci.failed`
  * is a kind of `github.pull_request.ci`, which is a kind of `github.pull_request`. An event of a type is an event of
  * every type above it.
  *
  * `name` is the full name; each child's is this one's and one more segment. `description` completes "a message
  * when …", with "it" standing for the subject; a type above every kind of subject, such as a source's root, says
  * instead what its types come from. `subject` is set on the type that is a kind of subject: every event at or below
  * it happens to one subject of that kind, such as one pull request. `attributes` are the values every event of this
  * type or below carries, for filters to test.
  */
final case class EventType(
    name: String,
    description: String,
    subject: Option[SubjectKind] = None,
    attributes: List[Attribute] = Nil,
    children: List[EventType] = Nil
) derives ReadWriter:
  /** This type and every type below it. */
  def all: List[EventType] = this :: children.flatMap(_.all)

  /** The names of the types below this one that aren't their parent's name and one more segment. */
  def misnamed: List[String] =
    children.filterNot(c => c.name.startsWith(name + ".") && !c.name.drop(name.length + 1).contains('.')).map(_.name) ++
      children.flatMap(_.misnamed)

object EventType:
  /** Whether an event of type `name` is an event of type `category`: it is that type or one below it. */
  def covers(category: String, name: String): Boolean = name == category || name.startsWith(category + ".")

/** How subjects of one kind are written, and when one ends: `endsWhen` completes "the subscription ends when …". A
  * kind without it never ends by itself.
  */
final case class SubjectKind(written: String, endsWhen: Option[String] = None) derives ReadWriter

/** A value every event of a type carries. */
final case class Attribute(name: String, description: String) derives ReadWriter

/** Event types from every installed source, each source's under its own roots. */
final class Catalog(val roots: List[EventType]):
  private val byName: Map[String, EventType] = roots.flatMap(_.all).map(t => t.name -> t).toMap

  def get(name: String): Option[EventType] = byName.get(name)

  /** The type named, or that there is none, with the types that there are nearby. */
  def find(name: String): Either[String, EventType] = byName.get(name).toRight(unknown(name))

  /** The type named and every type above it, nearest first; empty when there is no such type. */
  def lineage(name: String): List[EventType] =
    if !byName.contains(name) then Nil else namesFrom(name).flatMap(byName.get)

  /** `name` and each name above it, nearest first: `a.b.c`, `a.b`, `a`. */
  private def namesFrom(name: String): List[String] =
    name.split('.').toList.inits.filter(_.nonEmpty).map(_.mkString(".")).toList

  /** The kind of subject events of type `name` happen to: the nearest type at or above it that is a kind. */
  def kindOf(name: String): Option[EventType] = lineage(name).find(_.subject.isDefined)

  /** The attributes every event of type `name` carries: its own type's and those of every type above it. */
  def attributesOf(name: String): List[Attribute] = lineage(name).flatMap(_.attributes)

  /** Checks that `selection` names known types of one kind of subject, and only filters that can apply and test
    * attributes their events carry. Returns that kind, or what is wrong.
    */
  def validate(selection: Selection): Either[String, EventType] =
    val (unkinded, kinds) = selection.types.partitionMap(t => kindOfType(t))
    unkinded.headOption.toLeft(kinds.distinct).flatMap {
      case Nil         => Left("name at least one event type")
      case kind :: Nil => selection.filters.toList.flatMap(filterProblem(selection, _, _)).headOption.toLeft(kind)
      case several =>
        Left(s"the types name different kinds of subject (${several.map(_.name).mkString(", ")}); a subscription has one subject")
    }

  private def kindOfType(name: String): Either[String, EventType] =
    find(name).flatMap { t =>
      kindOf(name).toRight {
        val kinds = t.all.filter(_.subject.isDefined).map(_.name)
        s"$name is too general: it spans several kinds of subject (${kinds.mkString(", ")}); name one of them or a type below it"
      }
    }

  private def filterProblem(selection: Selection, key: String, filter: Filter): Option[String] =
    if !byName.contains(key) then Some(s"the filter on $key: ${unknown(key)}")
    else if !selection.overlaps(key) then
      Some(s"the filter on $key would never apply: no type subscribed to is $key, above it or below it")
    else
      val carried = attributesOf(key).map(_.name)
      filter.attributeNames.filterNot(carried.contains).toList.sorted match
        case Nil => None
        case missing =>
          val can = if carried.isEmpty then "no attributes" else carried.sorted.mkString(", ")
          Some(s"the filter on $key tests ${missing.mkString(", ")}, which not every $key event carries; it can test $can")

  private def unknown(name: String): String =
    namesFrom(name).drop(1).flatMap(byName.get).headOption match
      case Some(p) if p.children.nonEmpty =>
        s"there is no event type $name; the types below ${p.name} are ${p.children.map(_.name).mkString(", ")}"
      case Some(p) => s"there is no event type $name; ${p.name} has no types below it"
      case None    => s"there is no event type $name; the installed sources' types start with ${roots.map(_.name).mkString(", ")}"
