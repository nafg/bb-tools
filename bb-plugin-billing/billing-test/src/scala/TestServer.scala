package billing

import activitycore.{ActivityJson, SignalKind}
import bbplugin.Dyn.str
import bbplugin.{BbApi, SqliteStmt}
import billingcore.*

import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSImport

@js.native
@JSImport("node:sqlite", "DatabaseSync")
final class SqliteDatabase(@annotation.unused path: String) extends js.Object:
  def exec(sql: String): Unit          = js.native
  def prepare(sql: String): SqliteStmt = js.native

/** The plugin's whole server, on a database of its own, in a bb where `recorded` is the time recorded. Its threads bill to
  * `target`, except the `unchosen`, which nobody has said anything of; `parents` says which are under which. The other
  * plugins fail when asked for any of `failing`. Requests go in as the page's do.
  */
final class TestServer(
  recorded: Vector[Span],
  target: ZohoTarget,
  db: SqliteDatabase = SqliteDatabase(":memory:"),
  unchosen: Set[String] = Set.empty,
  parents: Map[String, String] = Map.empty,
  failing: Set[String] = Set.empty):
  private val kv       = js.Map.empty[String, js.Any]
  private val metadata =
    (recorded.map(_.threadId) ++ parents.values).distinct
      .map(t => t -> (if unchosen(t) then js.Dynamic.literal() else js.Dynamic.literal("zoho" -> Json.targetJs(target)))).toMap
  private var handlers = js.Dictionary.empty[js.Function1[js.Any, js.Promise[js.Dynamic]]]

  private def thread(id: String) =
    js.Dynamic.literal("id" -> id, "title" -> id, "projectId" -> "proj", "createdAt" -> 0, "archivedAt" -> null)

  private def answer(value: js.Any): js.Promise[js.Any]             = js.Promise.resolve[js.Any](value)
  private def ofThreads(args: js.Dynamic)(of: String => js.Dynamic) =
    answer(js.Dynamic.literal("threads" -> args.threadIds.asInstanceOf[js.Array[String]].map(of)))

  /** The other plugins it asks: the recorder, and a thread-summaries that has written nothing. */
  private def otherPlugin(method: String): js.Promise[js.Any] =
    method match
      case m if failing(m) => js.Promise.reject(js.Error(s"$m timed out"))
      case "intervals"    =>
        answer(js.Dynamic.literal("intervals" -> recorded.map(s =>
          ActivityJson.interval(activitycore.Interval(s.threadId, s.start, s.end, Set.empty[SignalKind]))
        ).toJSArray))
      case "agentSpans"   => answer(js.Dynamic.literal("agentSpans" -> js.Array()))
      case "signals"      => answer(js.Dynamic.literal("signals" -> js.Array()))
      case "stretchLines" => answer(js.Dynamic.literal("lines" -> js.Array()))
      case other          => js.Promise.reject(js.Error(s"the test's bb has no $other"))

  private val ignore = js.Any.fromFunction0(() => ())

  private val bb = js.Dynamic.literal(
    "log"        -> js.Dynamic.literal("debug" -> ignore, "info" -> ignore, "warn" -> ignore, "error" -> ignore),
    "settings"   -> js.Dynamic.literal("define" -> js.Any.fromFunction0(() =>
      js.Dynamic.literal("get" -> js.Any.fromFunction0(() =>
        answer(js.Dynamic.literal(
          "clientId"                -> "id",
          "clientSecret"            -> "secret",
          "organizationId"          -> "1",
          "refreshToken"            -> "token",
          "billingIncrementMinutes" -> 1
        ))
      ))
    )),
    "storage"    -> js.Dynamic.literal(
      "kv"       -> js.Dynamic.literal(
        "get" -> js.Any.fromFunction1((k: String) => answer(kv.getOrElse(k, js.undefined))),
        "set" -> js.Any.fromFunction2((k: String, v: js.Any) => { kv.update(k, v); answer(js.undefined) })
      ),
      "database" -> js.Any.fromFunction0(() => db),
      "migrate"  -> js.Any.fromFunction2 { (_: js.Any, statements: js.Array[String]) =>
        if db.prepare("PRAGMA table_info(submissions)").all().isEmpty then statements.foreach(db.exec)
      }
    ),
    "background" -> js.Dynamic.literal("schedule" -> ignore),
    "cli"        -> js.Dynamic.literal("register" -> ignore),
    "agents"     -> js.Dynamic.literal("registerTool" -> ignore),
    "status"     -> js.Dynamic.literal("needsConfiguration" -> ignore),
    "events"     -> js.Dynamic.literal("on" -> ignore),
    "realtime"   -> js.Dynamic.literal("publish" -> ignore),
    "rpc"        -> js.Dynamic.literal("register" -> js.Any.fromFunction2((_: js.Any, served: js.Any) =>
      handlers = served.asInstanceOf[js.Dictionary[js.Function1[js.Any, js.Promise[js.Dynamic]]]]
    )),
    "sdk"        -> js.Dynamic.literal(
      "projects" -> js.Dynamic.literal("list" -> js.Any.fromFunction0(() => answer(js.Array()))),
      "plugins"  -> js.Dynamic.literal("callRpc" -> js.Any.fromFunction1((args: js.Dynamic) => otherPlugin(str(args.method)))),
      "threads"  -> js.Dynamic.literal(
        "list"                            -> js.Any.fromFunction0(() => answer(metadata.keys.map(thread).toJSArray)),
        "get"                             -> js.Any.fromFunction1((args: js.Dynamic) => answer(thread(str(args.threadId)))),
        "timeline"                        -> js.Any.fromFunction0(() => answer(js.Dynamic.literal("rows" -> js.Array()))),
        "updatePluginMetadata"            -> js.Any.fromFunction1 { (args: js.Dynamic) =>
          answer(js.Dynamic.global.Object.assign(metadata(str(args.threadId)), args.set))
        },
        "experimental_listPluginMetadata" -> js.Any.fromFunction1((args: js.Dynamic) =>
          ofThreads(args)(t => js.Dynamic.literal("threadId" -> t, "metadata" -> metadata(t)))
        ),
        "experimental_listAncestors"      -> js.Any.fromFunction1((args: js.Dynamic) =>
          ofThreads(args)(t => js.Dynamic.literal("threadId" -> t, "ancestorIds" -> List.unfold(t)(parents.get(_).map(p => (p, p))).toJSArray))
        )
      )
    )
  )

  plugin(bb.asInstanceOf[BbApi])

  /** The reply to the request, or a failed future with what the page would be told. */
  def apply(request: BillingRpc[?]): Future[js.Dynamic] =
    handlers(request.method)(WireJs.toJs(request.encode)).toFuture

  /** The thread's time that a send could still take. */
  def unbilled(threadId: String): Future[Set[Span]] =
    apply(BillingRpc.Draft(threadId, subthreads = false, DraftPick.AllUnbilled)).map(
      _.windows.asInstanceOf[js.Array[js.Dynamic]].map(w => Span.parse(str(w.key)).get).toSet
    )
