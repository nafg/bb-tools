package billing

import bbplugin.Dyn.str

import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/** How Zoho takes one request to create or delete a time entry. */
enum ZohoAnswer:
  case Accepts
  case Refuses

  /** The connection breaks, whether or not Zoho had `carriedOut` the request by then. */
  case BreaksOff(carriedOut: Boolean)

  /** It answers with an error status that does not say whether the request was `carriedOut`. */
  case Fails(status: Int, carriedOut: Boolean)

  /** Carried out, but the answer never comes. */
  case Hangs

final case class EntryInZoho(id: String, day: String, logTime: String, notes: String)

/** Zoho Books, answering in place of the global `fetch`. It takes the next requests to change an entry as `answers` says
  * in turn, and accepts those after them. The rest it only lists, as they are given in Zoho's own form.
  */
final class FakeZoho:
  var entries: Vector[EntryInZoho] = Vector.empty
  var answers: Vector[ZohoAnswer]  = Vector.empty

  /** The entries listed as on no invoice. */
  var unbilled: Vector[js.Dynamic] = Vector.empty
  var invoices: Vector[js.Dynamic] = Vector.empty

  /** Each whole, as Zoho gives it when asked for it alone. Listed, they lack `tasks` and `project_details`. */
  var projects: Vector[js.Dynamic]  = Vector.empty
  var recurring: Vector[js.Dynamic] = Vector.empty

  /** Whether its replies lack the lists they are asked for. */
  var withoutLists: Boolean = false

  /** How many times it was asked to create an entry. */
  var creates: Int = 0

  private def response(status: Int, body: js.Any): js.Any =
    js.Dynamic.newInstance(js.Dynamic.global.Response)(js.JSON.stringify(body), js.Dynamic.literal("status" -> status))

  private def change(carryOut: () => js.Any): Future[js.Any] =
    val answer = answers.headOption.getOrElse(ZohoAnswer.Accepts)
    answers = answers.drop(1)
    def carry(really: Boolean) = if really then { val _ = carryOut() }
    answer match
      case ZohoAnswer.Accepts             => Future.successful(carryOut())
      case ZohoAnswer.Refuses             => Future.successful(response(400, js.Dynamic.literal("message" -> "not allowed")))
      case ZohoAnswer.BreaksOff(really)   =>
        carry(really)
        Future.failed(new RuntimeException("connection reset"))
      case ZohoAnswer.Fails(code, really) =>
        carry(really)
        Future.successful(response(code, js.Dynamic.literal("message" -> "try again later")))
      case ZohoAnswer.Hangs               =>
        carry(true)
        Promise[js.Any]().future

  private def create(body: js.Dynamic): Future[js.Any] =
    creates += 1
    change { () =>
      val entry = EntryInZoho(s"zoho-$creates", str(body.log_date), str(body.log_time), str(body.notes))
      entries :+= entry
      response(201, js.Dynamic.literal("time_entry" -> js.Dynamic.literal("time_entry_id" -> entry.id)))
    }

  private def delete(id: String): Future[js.Any] =
    if !entries.exists(_.id == id) then Future.successful(response(404, js.Dynamic.literal("message" -> "no such entry")))
    else
      change { () =>
        entries = entries.filterNot(_.id == id)
        response(200, js.Dynamic.literal())
      }

  private def listed(key: String, items: Vector[js.Dynamic], without: String*): Future[js.Any] =
    Future.successful(response(200, if withoutLists then js.Dynamic.literal() else js.Dynamic.literal(key -> items.map { item =>
      val copy = js.Dynamic.global.Object.assign(js.Dynamic.literal(), item).asInstanceOf[js.Dictionary[js.Any]]
      without.foreach(copy.remove)
      copy
    }.toJSArray)))

  private def one(key: String, items: Vector[js.Dynamic], idField: String, id: String): Future[js.Any] =
    Future.successful(items.find(i => str(i.selectDynamic(idField)) == id).fold(
      response(404, js.Dynamic.literal("message" -> s"no such $key"))
    )(item => response(200, js.Dynamic.literal(key -> item))))

  private def fetch(url: String, init: js.Dynamic): Future[js.Any] =
    val path         = url.takeWhile(_ != '?')
    val invoiceState = """[?&]status=(\w+)""".r.findFirstMatchIn(url).map(_.group(1))
    (str(init.method), path) match
      case ("POST", p) if p.endsWith("/oauth/v2/token")           =>
        Future.successful(response(200, js.Dynamic.literal("access_token" -> "token", "expires_in" -> 3600)))
      case ("GET", p) if p.endsWith("/users/me")                  =>
        Future.successful(response(200, js.Dynamic.literal("user" -> js.Dynamic.literal("user_id" -> "1"))))
      case ("GET", p) if p.contains("/organizations/")            =>
        Future.successful(response(200, js.Dynamic.literal("organization" -> js.Dynamic.literal("time_zone" -> "UTC"))))
      case ("GET", p) if p.endsWith("/invoices")                  =>
        listed("invoices", invoices.filter(i => invoiceState.forall {
          case "unpaid" => Set("sent", "overdue", "partially_paid")(str(i.status))
          case other    => str(i.status) == other
        }))
      case ("GET", p) if p.endsWith("/recurringinvoices")         => listed("recurring_invoices", recurring, "project_details")
      case ("GET", p) if p.contains("/recurringinvoices/")        =>
        one("recurring_invoice", recurring, "recurring_invoice_id", p.split('/').last)
      case ("GET", p) if p.endsWith("/projects")                  => listed("projects", projects, "tasks")
      case ("GET", p) if url.contains("Status.Unbilled")          => listed("time_entries", unbilled)
      case ("GET", p) if p.endsWith("/projects/timeentries")      =>
        Future.successful(response(200, js.Dynamic.literal("time_entries" -> entries.map(e =>
          js.Dynamic.literal("time_entry_id" -> e.id, "log_date" -> e.day, "log_time" -> e.logTime, "notes" -> e.notes)
        ).toJSArray)))
      case ("POST", p) if p.endsWith("/projects/timeentries")     => create(js.JSON.parse(str(init.body)))
      case ("DELETE", p) if p.contains("/projects/timeentries/") => delete(p.split('/').last)
      case ("GET", p) if p.contains("/projects/")                 => one("project", projects, "project_id", p.split('/').last)
      case (method, p)                                            =>
        Future.failed(new RuntimeException(s"the fake Zoho does not know $method $p"))

  js.Dynamic.global.fetch = js.Any.fromFunction2((url: String, init: js.Dynamic) => fetch(url, init).toJSPromise)
