package subscriptionsource

import upickle.default.*

/** Something that happened to a subscribed subject.
  *
  * `text` tells a subscriber about it. Events that share a `heading` are listed under it once, each one's `text` an item
  * of that list. `byThread` is the bb thread that caused it, when the source can tell; a thread is not told about what
  * it caused itself.
  */
final case class Event(
    @upickle.implicits.key("type") eventType: String,
    text: String,
    attributes: Map[String, AttributeValue] = Map.empty,
    heading: Option[String] = None,
    byThread: Option[String] = None
) derives ReadWriter

/** The value of an event's attribute: one string, or several, such as every file a change touched. Written as a JSON
  * string or an array of strings.
  */
enum AttributeValue:
  case One(value: String)
  case Many(values: List[String])

  def all: List[String] = this match
    case One(value)   => List(value)
    case Many(values) => values

object AttributeValue:
  given ReadWriter[AttributeValue] = readwriter[ujson.Value].bimap(
    {
      case One(value)   => ujson.Str(value)
      case Many(values) => ujson.Arr.from(values.map(ujson.Str(_)))
    },
    {
      case ujson.Str(value) => One(value)
      case ujson.Arr(items) => Many(items.map(_.str).toList)
      case other            => throw upickle.core.Abort(s"an attribute is a string or an array of strings, not ${other.render()}")
    }
  )
