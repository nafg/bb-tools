package subscriptionsource

import upickle.default.*

/** Which of a subject's events a subscription delivers: those of one of `types` or a type below it, that pass every
  * filter keyed by their type or a type above it. A filter keyed by `github.pull_request.comment` thus narrows
  * comments only, and one keyed by `github.pull_request` narrows everything about the pull request.
  */
final case class Selection(types: List[String], filters: Map[String, Filter] = Map.empty):
  def delivers(event: Event): Boolean =
    types.exists(EventType.covers(_, event.eventType)) &&
      filters.forall((key, filter) => !EventType.covers(key, event.eventType) || filter.matches(event.attributes))

  /** Whether an event could be of a type subscribed to and of type `name` both: one of them is the other or above it. */
  def overlaps(name: String): Boolean = types.exists(t => EventType.covers(t, name) || EventType.covers(name, t))

  /** The same selection with its types sorted, each once, and none that another one covers. */
  def normalized: Selection =
    copy(types = types.distinct.filterNot(t => types.exists(other => other != t && EventType.covers(other, t))).sorted)

/** A test of an event's attributes. The dialects are named after CloudEvents' filter dialects, with `contains` and
  * `exists` added. Comparisons are case-sensitive. An attribute with several values passes a test when one of them
  * does; one the event lacks fails every test, so `not` passes it.
  */
enum Filter:
  /** Each attribute named has a value: one the event lacks, or an empty list, fails. */
  case Exists(names: List[String])
  /** Each attribute named equals its value. */
  case Exact(values: Map[String, String])
  /** Each attribute named starts with its value. */
  case Prefix(values: Map[String, String])
  /** Each attribute named ends with its value. */
  case Suffix(values: Map[String, String])
  /** Each attribute named contains its value. */
  case Contains(values: Map[String, String])
  case AllOf(filters: List[Filter])
  case AnyOf(filters: List[Filter])
  case Not(filter: Filter)

  def matches(attributes: Map[String, AttributeValue]): Boolean =
    def each(values: Map[String, String])(passes: (String, String) => Boolean) =
      values.forall((name, value) => attributes.get(name).exists(_.all.exists(passes(_, value))))
    this match
      case Exists(names)    => names.forall(name => attributes.get(name).exists(_.all.nonEmpty))
      case Exact(values)    => each(values)(_ == _)
      case Prefix(values)   => each(values)(_.startsWith(_))
      case Suffix(values)   => each(values)(_.endsWith(_))
      case Contains(values) => each(values)(_.contains(_))
      case AllOf(filters)   => filters.forall(_.matches(attributes))
      case AnyOf(filters)   => filters.exists(_.matches(attributes))
      case Not(filter)      => !filter.matches(attributes)

  /** Every attribute this filter tests. */
  def attributeNames: Set[String] = this match
    case Exists(names)    => names.toSet
    case Exact(values)    => values.keySet
    case Prefix(values)   => values.keySet
    case Suffix(values)   => values.keySet
    case Contains(values) => values.keySet
    case AllOf(filters)   => filters.flatMap(_.attributeNames).toSet
    case AnyOf(filters)   => filters.flatMap(_.attributeNames).toSet
    case Not(filter)      => filter.attributeNames

/** Filters are written as JSON objects with one key, the dialect: `{"exact": {"author": "alice"}}`,
  * `{"exists": ["files"]}`, `{"any": [filter, …]}`, `{"not": filter}`.
  */
object Filter:
  private val Dialects = "exists, exact, prefix, suffix, contains, all, any or not"

  def fromJson(json: ujson.Value): Either[String, Filter] =
    def names(dialect: String, value: ujson.Value) = value match
      case ujson.Arr(items) if items.nonEmpty && items.forall(_.strOpt.isDefined) => Right(items.map(_.str).toList)
      case other => Left(s"$dialect takes a non-empty array of attribute names, not ${other.render()}")
    def values(dialect: String, value: ujson.Value) = value match
      case ujson.Obj(fields) if fields.nonEmpty && fields.values.forall(_.strOpt.isDefined) =>
        Right(fields.view.mapValues(_.str).toMap)
      case other => Left(s"$dialect takes an object from attribute names to strings, not ${other.render()}")
    def filters(dialect: String, value: ujson.Value) = value match
      case ujson.Arr(items) if items.nonEmpty =>
        val (errors, parsed) = items.toList.partitionMap(fromJson)
        errors.headOption.toLeft(parsed)
      case other => Left(s"$dialect takes a non-empty array of filters, not ${other.render()}")
    json match
      case ujson.Obj(fields) if fields.size == 1 =>
        val (dialect, value) = fields.head
        dialect match
          case "exists"   => names(dialect, value).map(Exists(_))
          case "exact"    => values(dialect, value).map(Exact(_))
          case "prefix"   => values(dialect, value).map(Prefix(_))
          case "suffix"   => values(dialect, value).map(Suffix(_))
          case "contains" => values(dialect, value).map(Contains(_))
          case "all"      => filters(dialect, value).map(AllOf(_))
          case "any"      => filters(dialect, value).map(AnyOf(_))
          case "not"      => fromJson(value).map(Not(_))
          case other      => Left(s"$other is not a filter dialect; a filter is one of $Dialects")
      case other => Left(s"a filter is an object with one key, one of $Dialects, not ${other.render()}")

  def toJson(filter: Filter): ujson.Value =
    def values(map: Map[String, String]) = ujson.Obj.from(map.view.mapValues(ujson.Str(_)))
    filter match
      case Exists(ns)  => ujson.Obj("exists" -> ujson.Arr.from(ns.map(ujson.Str(_))))
      case Exact(v)    => ujson.Obj("exact" -> values(v))
      case Prefix(v)   => ujson.Obj("prefix" -> values(v))
      case Suffix(v)   => ujson.Obj("suffix" -> values(v))
      case Contains(v) => ujson.Obj("contains" -> values(v))
      case AllOf(fs)   => ujson.Obj("all" -> ujson.Arr.from(fs.map(toJson)))
      case AnyOf(fs)   => ujson.Obj("any" -> ujson.Arr.from(fs.map(toJson)))
      case Not(f)      => ujson.Obj("not" -> toJson(f))

  given ReadWriter[Filter] =
    readwriter[ujson.Value].bimap(toJson, json => fromJson(json).fold(e => throw upickle.core.Abort(e), identity))

  /** Filters keyed by event type, from a JSON object such as `{"github.pull_request.comment": {"contains": …}}`. */
  def byType(json: ujson.Value): Either[String, Map[String, Filter]] = json match
    case ujson.Obj(fields) =>
      val (errors, parsed) = fields.toList.partitionMap { (key, value) =>
        fromJson(value).left.map(e => s"the filter on $key: $e").map(key -> _)
      }
      errors.headOption.toLeft(parsed.toMap)
    case other => Left(s"filters are an object from event types to filters, not ${other.render()}")
