package subscriptionsourcerpc

import bbplugin.*
import subscriptionsource.*
import upickle.default.{read, write, Reader, Writer}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/** Contract values as the plain JavaScript values bb's RPC carries. */
object Json:
  def toJs[A: Writer](value: A): js.Any = js.JSON.parse(write(value))
  def fromJs[A: Reader](value: js.Any): A = read[A](js.JSON.stringify(value))

/** A source plugin's side: registers the methods the subscriptions plugin calls. `eventTypes` are the roots of the
  * types this source produces, which the subscriptions plugin routes by.
  */
object SourceServer:
  def register(
      bb: BbApi,
      eventTypes: List[EventType],
      resolve: ResolveRequest => Resolution,
      check: CheckRequest => Future[CheckResult]
  )(using ExecutionContext): Unit =
    // Discoverable methods must publish a schema; an empty one accepts anything, and the handlers check their input.
    val any = StandardSchema.describedBy(js.Dynamic.literal())
    bb.rpc.register(
      js.Dynamic.literal(
        SourceMethods.EventTypes -> js.Dynamic.literal("input" -> any, "output" -> any),
        SourceMethods.Resolve    -> js.Dynamic.literal("input" -> any, "output" -> any),
        SourceMethods.Check      -> js.Dynamic.literal("input" -> any, "output" -> any)
      ),
      js.Dynamic.literal(
        SourceMethods.EventTypes -> js.Any.fromFunction1((_: js.Any) =>
          js.Dynamic.literal("eventTypes" -> Json.toJs(eventTypes))
        ),
        SourceMethods.Resolve -> js.Any.fromFunction1((input: js.Any) =>
          Json.toJs(resolve(Json.fromJs[ResolveRequest](input)))
        ),
        SourceMethods.Check -> js.Any.fromFunction1((input: js.Any) =>
          Future(Json.fromJs[CheckRequest](input)).flatMap(check).map(Json.toJs(_)).toJSPromise
        )
      ),
      js.Dynamic.literal(
        "experimental_discoverable" -> true,
        "experimental_description"  -> s"Subscription source for ${eventTypes.map(_.name + ".*").mkString(", ")} events"
      )
    )

/** A source as the subscriptions plugin sees it: another plugin, called through its registered methods. */
final class SourceClient(bb: BbApi, val pluginId: String)(using ExecutionContext):
  private def call(method: String, input: js.Any): Future[js.Any] =
    val called = bb.sdk.plugins
      .callRpc(
        js.Dynamic.literal(
          "pluginId"     -> pluginId,
          "method"       -> method,
          "input"        -> input,
          "outputSchema" -> js.Dynamic.literal("parse" -> js.Any.fromFunction1((result: js.Any) => result))
        )
      )
      .toFuture
    // bb reports a failed call as "BbHttpError: HTTP 500: <the source's message>"; the source's message is what a
    // thread needs to read.
    called.recoverWith { case e =>
      val message = Option(e.getMessage).getOrElse("").replaceFirst("""^(?:\w+Error: )?HTTP \d+: """, "")
      Future.failed(Exception(message))
    }

  def eventTypes(): Future[List[EventType]] =
    call(SourceMethods.EventTypes, null).map(r => Json.fromJs[List[EventType]](r.asInstanceOf[js.Dynamic].eventTypes))

  def resolve(request: ResolveRequest): Future[Resolution] =
    call(SourceMethods.Resolve, Json.toJs(request)).map(Json.fromJs[Resolution])

  def check(request: CheckRequest): Future[CheckResult] =
    call(SourceMethods.Check, Json.toJs(request)).map(Json.fromJs[CheckResult])

object SourceClient:
  /** Every installed plugin that registered the source methods. */
  def discover(bb: BbApi)(using ExecutionContext): Future[List[SourceClient]] =
    bb.sdk.plugins
      .experimental_discoverRpc(js.Dynamic.literal("method" -> SourceMethods.Check))
      .toFuture
      .map(_.toList.flatMap { m =>
        Option(m.pluginId).filter(js.typeOf(_) == "string").map(id => SourceClient(bb, id.asInstanceOf[String]))
      }.distinctBy(_.pluginId))
