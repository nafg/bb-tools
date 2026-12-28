package subscriptions

import bbplugin.{BbApi, Dyn, SqliteDb}
import subscriptionsource.{CheckResult, Event, Selection}
import subscriptionsourcerpc.Json

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

@js.native
@JSImport("node:sqlite", "DatabaseSync")
final class SqliteDatabase(@annotation.unused path: String) extends js.Object:
  def exec(sql: String): Unit = js.native

class CancelDuringPollTest extends munit.FunSuite:
  /** One subscription, whose subject has something to tell each time it is checked and is never finished. */
  private final class Subscribed(whileChecking: Subscribed => Unit = _ => (), whileSending: Subscribed => Unit = _ => ()):
    private val database = SqliteDatabase(":memory:")
    Store.migrations.foreach(database.exec)
    private val store = Store(database.asInstanceOf[SqliteDb])
    private val id    = store.add(
      "thr_subscriber",
      "forge",
      "forge.request",
      "request 1",
      Selection(List("forge.request")),
      prompt = None,
      first = CheckResult("0", "request 1", "open", "link", Nil, finished = false)
    )

    var sent = Vector.empty[String]

    private def answer(value: js.Any): js.Promise[js.Any] = js.Promise.resolve[js.Any](value)

    private val bb = js.Dynamic.literal(
      "log" -> js.Dynamic.literal("warn" -> js.Any.fromFunction1((message: String) => fail(message))),
      "sdk" -> js.Dynamic.literal(
        "threads" -> js.Dynamic.literal(
          "get"  -> js.Any.fromFunction0(() => answer(js.Dynamic.literal("archivedAt" -> null))),
          "send" -> js.Any.fromFunction1 { (message: js.Dynamic) =>
            sent :+= Dyn.str(message.input.asInstanceOf[js.Array[js.Dynamic]](0).text)
            whileSending(this)
            answer(js.Dynamic.literal())
          }
        ),
        "plugins" -> js.Dynamic.literal(
          "experimental_discoverRpc" -> js.Any.fromFunction0(() => answer(js.Array(js.Dynamic.literal("pluginId" -> "forge")))),
          "callRpc"                  -> js.Any.fromFunction0 { () =>
            whileChecking(this)
            answer(Json.toJs(
              CheckResult("1", "request 1", "open", "link", List(Event("forge.request.pushed", "It was pushed to.")), finished = false)
            ))
          }
        )
      )
    ).asInstanceOf[BbApi]

    private val sources = Sources(bb)
    val poller          = Poller(bb, store, sources)

    def cancel(): Unit    = assert(Actions(bb, store, sources).cancel(id, Some("thr_subscriber")).isRight)
    def isActive: Boolean = store.get(id).isDefined

  test("a subscription canceled while its subject is being checked stays canceled, and its thread gets no message"):
    val subscribed = Subscribed(whileChecking = _.cancel())
    subscribed.poller.pollAll().map { _ =>
      assertEquals(subscribed.sent, Vector.empty)
      assert(!subscribed.isActive)
    }

  test("a subscription canceled while its thread is being sent a message stays canceled"):
    val subscribed = Subscribed(whileSending = _.cancel())
    subscribed.poller.pollAll().map { _ =>
      assertEquals(subscribed.sent.size, 1)
      assert(!subscribed.isActive)
    }
