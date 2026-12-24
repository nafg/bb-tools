package billing

import bbplugin.Dyn.{number, str}
import billingcore.{Client, OpenInvoice, UninvoicedEntry, ZohoEntries, ZohoOpen, ZohoPlace, ZohoTerms}
import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.URIUtils.encodeURIComponent

class ZohoException(message: String) extends Exception(message)

/** Zoho did not do what was asked: it said no, with HTTP `status`, or was never reached for want of an access token
  * (no status). Any other failure leaves open whether it was done.
  */
final class ZohoRefusal(message: String, val status: Option[Int]) extends ZohoException(message)

final case class ZohoCredentials(clientId: String, clientSecret: String, organizationId: String, refreshToken: String)

final case class ZohoOrganization(name: String, timeZone: String)
final case class ZohoProject(projectId: String, projectName: String, customerId: String, customerName: String)
final case class ZohoTask(taskId: String, taskName: String)

/** What Zoho holds that is not money yet, and the terms of any project and task, by their ids. */
final case class ZohoOpenRead(open: ZohoOpen, terms: (String, String) => ZohoTerms)

/** Zoho Books REST (https://www.zoho.com/books/api/v3/). Access tokens come from the refresh token and are kept until
  * shortly before they expire. Every request carries the organization id.
  */
class ZohoClient(credentials: ZohoCredentials, log: String => Unit)(using ExecutionContext):
  private val accountsUrl = "https://accounts.zoho.com/oauth/v2/token"
  private val apiUrl      = "https://www.zohoapis.com/books/v3"

  private var accessToken: Option[(String, Double)] = None

  /** The refresh under way, so requests made together share one new token instead of each asking for its own. */
  private var refreshing: Option[Future[String]] = None

  /** The local day and how many API calls were made on it; logged every [[CallsLoggedEvery]] calls, since Zoho
    * limits the calls an organization makes in a day.
    */
  private var callsOnDay: (String, Int) = ("", 0)
  private val CallsLoggedEvery          = 25

  private def counted(method: String, path: String): Unit =
    val day   = new js.Date().asInstanceOf[js.Dynamic].toLocaleDateString("en-CA").asInstanceOf[String]
    val calls = if callsOnDay._1 == day then callsOnDay._2 + 1 else 1
    callsOnDay = (day, calls)
    if calls % CallsLoggedEvery == 0 then log(s"Zoho API: $calls calls on $day from this plugin since it started (last: $method $path)")

  private def fetch(url: String, init: js.Dynamic): Future[js.Dynamic] =
    js.Dynamic.global.fetch(url, init).asInstanceOf[js.Promise[js.Dynamic]].toFuture

  private def readJson(response: js.Dynamic, what: String): Future[js.Dynamic] =
    response.text().asInstanceOf[js.Promise[String]].toFuture.flatMap { text =>
      val status  = number(response.status).fold(0)(_.toInt)
      val parsed  = scala.util.Try(js.JSON.parse(text)).toOption
      val message = parsed.map(_.message).map(str).filter(_.nonEmpty).getOrElse(text.take(300))
      val failure = s"Zoho $what failed ($status): $message"
      // A 408 is a timeout, after which the request may still have been carried out.
      if status >= 400 && status < 500 && status != 408 then Future.failed(ZohoRefusal(failure, Some(status)))
      else if status >= 400 then Future.failed(ZohoException(failure))
      else
        parsed match
          case Some(json) => Future.successful(json)
          case None       => Future.failed(ZohoException(s"Zoho $what returned something other than JSON"))
    }

  private def token: Future[String] =
    accessToken match
      case Some((token, expiresAt)) if js.Date.now() < expiresAt => Future.successful(token)
      case _ if refreshing.nonEmpty                              => refreshing.get
      case _                                                     =>
        val form = js.Dynamic.newInstance(js.Dynamic.global.URLSearchParams)()
        val _    = form.set("grant_type", "refresh_token")
        val _    = form.set("client_id", credentials.clientId)
        val _    = form.set("client_secret", credentials.clientSecret)
        val _    = form.set("refresh_token", credentials.refreshToken)
        val refresh = fetch(accountsUrl, js.Dynamic.literal("method" -> "POST", "body" -> form))
          .flatMap(readJson(_, "token refresh"))
          .flatMap { json =>
            val token = str(json.access_token)
            val error = str(json.error)
            if token.isEmpty then
              Future.failed(ZohoException(
                s"Zoho token refresh failed: ${if error.isEmpty then "no access token in the response" else error}"
              ))
            else
              val expiresIn = json.expires_in.asInstanceOf[js.UndefOr[Double]].getOrElse(3600.0)
              accessToken = Some((token, js.Date.now() + (expiresIn - 60) * 1000))
              log("Zoho access token refreshed")
              Future.successful(token)
          }
          .andThen(_ => refreshing = None)
        refreshing = Some(refresh)
        refresh

  private def request(
    method: String,
    path: String,
    query: Seq[(String, String)],
    body: Option[js.Any]): Future[js.Dynamic] =
    token.recoverWith { case e => Future.failed(ZohoRefusal(errorMessage(e), None)) }.flatMap { token =>
      val params  = (("organization_id" -> credentials.organizationId) +: query)
        .map((k, v) => s"${encodeURIComponent(k)}=${encodeURIComponent(v)}")
        .mkString("&")
      val headers = js.Dynamic.literal("Authorization" -> s"Zoho-oauthtoken $token")
      val init    = js.Dynamic.literal("method" -> method, "headers" -> headers)
      body.foreach { b =>
        headers.updateDynamic("Content-Type")("application/json")
        init.updateDynamic("body")(js.JSON.stringify(b.asInstanceOf[js.Object]))
      }
      counted(method, path)
      fetch(s"$apiUrl$path?$params", init).flatMap(readJson(_, s"$method $path"))
    }

  def organization(): Future[ZohoOrganization] =
    request("GET", s"/organizations/${credentials.organizationId}", Nil, None).map { json =>
      val org = json.organization
      ZohoOrganization(str(org.name), str(org.time_zone))
    }

  /** The user the credentials belong to; time entries are logged under this id. */
  def currentUserId(): Future[String] =
    request("GET", "/users/me", Nil, None).map { json =>
      val id = str(json.user.user_id)
      if id.isEmpty then throw ZohoException("Zoho GET /users/me returned no user_id") else id
    }

  /** Every item of a list, of all its pages. Zoho gives an empty list when there are none, so a reply without the list
    * is an error: taken for none, an entry already in Zoho could be billed again.
    */
  private def pages(path: String, query: Seq[(String, String)], key: String): Future[Vector[js.Dynamic]] =
    def page(n: Int, acc: Vector[js.Dynamic]): Future[Vector[js.Dynamic]] =
      request("GET", path, query ++ Seq("page" -> n.toString, "per_page" -> "200"), None).flatMap { json =>
        val items =
          json.selectDynamic(key).asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]].toOption
            .fold(throw ZohoException(s"Zoho GET $path answered without $key"))(_.toVector)
        val more  = json.page_context.asInstanceOf[js.UndefOr[js.Dynamic]].toOption
          .exists(_.has_more_page.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false))
        if more && items.nonEmpty then page(n + 1, acc ++ items) else Future.successful(acc ++ items)
      }
    page(1, Vector.empty)

  def activeProjects(): Future[Vector[ZohoProject]] =
    pages("/projects", Seq("filter_by" -> "Status.Active"), "projects").map(_.map { p =>
      ZohoProject(str(p.project_id), str(p.project_name), str(p.customer_id), str(p.customer_name))
    })

  def tasks(projectId: String): Future[Vector[ZohoTask]] =
    request("GET", s"/projects/$projectId/tasks", Nil, None).map { json =>
      // The documented key is `task`; accept `tasks` too.
      val items = List("task", "tasks").iterator
        .map(k => json.selectDynamic(k).asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]])
        .collectFirst { case arr if arr.isDefined => arr.get.toVector }
        .getOrElse(Vector.empty)
      items.map(t => ZohoTask(str(t.task_id), str(t.task_name)))
    }

  /** Time entries logged in the date range for the project, whoever created them. */
  def timeEntries(fromDate: String, toDate: String, projectId: String): Future[Vector[ZohoExistingEntry]] =
    pages(
      "/projects/timeentries",
      Seq("from_date" -> fromDate, "to_date" -> toDate, "project_id" -> projectId),
      "time_entries"
    ).map(_.map { e =>
      ZohoExistingEntry(
        timeEntryId = str(e.time_entry_id),
        date = str(e.log_date),
        logTime = str(e.log_time),
        taskName = str(e.task_name),
        userName = str(e.user_name),
        notes = str(e.notes),
        billedStatus = str(e.billed_status)
      )
    })

  /** What a recurring invoice bills by itself when it next runs: the projects' hours. */
  private final case class Recurring(modified: String, projectIds: Vector[String])

  /** By the recurring invoice's id. Zoho lists recurring invoices without their projects, and each one's own reply takes
    * a call; it is asked for again when the listing says it was modified since.
    */
  private var recurringRead: Map[String, Recurring] = Map.empty

  /** The day of the next invoice that Zoho makes by itself of each project's hours, by the project's id. */
  private def invoicedByItself(): Future[Map[String, String]] =
    pages("/recurringinvoices", Nil, "recurring_invoices").flatMap { all =>
      val active = all.filter(r => str(r.status) == "active" && str(r.next_invoice_date).nonEmpty)
      Future.traverse(active) { r =>
        val id       = str(r.recurring_invoice_id)
        val modified = str(r.last_modified_time)
        recurringRead.get(id).filter(_.modified == modified).fold(
          request("GET", s"/recurringinvoices/$id", Nil, None).map { json =>
            val projects = json.recurring_invoice.project_details.asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]]
            val read     = Recurring(modified, projects.fold(Vector.empty)(_.toVector.map(p => str(p.project_id))))
            recurringRead = recurringRead.updated(id, read)
            read
          }
        )(Future.successful).map(_.projectIds.map(_ -> str(r.next_invoice_date)))
      }
    }.map(_.flatten.groupMapReduce(_._1)(_._2)((a, b) => if a < b then a else b))

  private def cents(amount: js.Dynamic): Option[Long] = number(amount).map(a => math.round(a * 100))

  /** Cents an hour, by project and task, for the projects among `wanted`: a project has one rate, or one for each task. A
    * project billed at its workers' rates has none here.
    */
  private def rates(projects: Vector[js.Dynamic], wanted: Set[String]): Future[(String, String) => Option[Long]] =
    val byProject = projects.flatMap(p => cents(p.rate).filter(_ => str(p.billing_type) == "based_on_project_hours").map(str(p.project_id) -> _)).toMap
    val byTask    = projects.filter(p => str(p.billing_type) == "based_on_task_hours").map(p => str(p.project_id)).filter(wanted)
    Future.traverse(byTask) { id =>
      request("GET", s"/projects/$id", Nil, None).map { json =>
        val tasks = json.project.tasks.asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]].fold(Vector.empty[js.Dynamic])(_.toVector)
        tasks.flatMap(t => cents(t.rate).map((id, str(t.task_id)) -> _))
      }
    }.map(_.flatten.toMap).map(ofTask => (project, task) => byProject.get(project).orElse(ofTask.get((project, task))))

  private def invoices(status: String): Future[Vector[OpenInvoice]] =
    pages("/invoices", Seq("status" -> status), "invoices").map(_.map { i =>
      val invoice                    = str(i.invoice_number)
      // An invoice in another currency says what one unit of it is worth in the organization's.
      def own(amount: js.Dynamic, what: String) =
        number(amount).map(a => math.round(a * number(i.exchange_rate).getOrElse(1.0) * 100))
          .getOrElse(throw ZohoException(s"Zoho listed invoice $invoice without a $what"))
      OpenInvoice(
        clientOf(i),
        project = str(i.project_name),
        number = invoice,
        url = s"https://books.zoho.com/app/${credentials.organizationId}#/invoices/${str(i.invoice_id)}",
        day = str(i.date),
        dueDay = str(i.due_date),
        totalCents = own(i.total, "total"),
        balanceCents = own(i.balance, "balance"),
        draft = str(i.status) == "draft"
      )
    })

  private def clientOf(item: js.Dynamic): Client = Client(str(item.customer_id), str(item.customer_name))

  /** The day of each client's latest invoice for a project, by the client's id, among the organization's last 200. */
  private def lastInvoiced(): Future[Map[String, String]] =
    request("GET", "/invoices", Seq("sort_column" -> "date", "sort_order" -> "D", "page" -> "1", "per_page" -> "200"), None).map(
      _.invoices.asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]].fold(Vector.empty[js.Dynamic])(_.toVector)
        .filter(i => str(i.project_name).nonEmpty && !Set("draft", "void")(str(i.status)))
        .groupMapReduce(i => str(i.customer_id))(i => str(i.date))((a, b) => if a > b then a else b)
    )

  /** What of Zoho is not money yet, of every client and any age: the billable time entries on no invoice and the invoices
    * not paid in full.
    */
  def open(): Future[ZohoOpenRead] =
    val unbilled  = pages("/projects/timeentries", Seq("filter_by" -> "Status.Unbilled"), "time_entries")
    val listed    = pages("/projects", Seq("filter_by" -> "Status.All"), "projects")
    val automatic = invoicedByItself()
    val unpaid    = invoices("unpaid")
    val drafts    = invoices("draft")
    val last      = lastInvoiced()
    for
      entries  <- unbilled
      projects <- listed
      active    = projects.filter(p => str(p.status) == "active").map(p => str(p.project_id))
      rate     <- rates(projects, active.toSet ++ entries.map(e => str(e.project_id)))
      byItself <- automatic
      u        <- unpaid
      d        <- drafts
      l        <- last
    yield
      val terms = (project: String, task: String) => ZohoTerms(rate(project, task), byItself.get(project))
      ZohoOpenRead(
        ZohoOpen(
          entries.map(e =>
            UninvoicedEntry(
              ZohoPlace(clientOf(e), str(e.project_name), Some(terms(str(e.project_id), str(e.task_id)))),
              str(e.log_date),
              ZohoEntries.minutesOf(str(e.log_time)),
              str(e.notes)
            )
          ),
          u ++ d,
          l
        ),
        terms
      )

  private def entryId(what: String)(json: js.Dynamic): Future[String] =
    val id = str(json.time_entry.time_entry_id)
    if id.isEmpty then Future.failed(ZohoException(s"Zoho $what returned no time_entry_id")) else Future.successful(id)

  /** Creates a time entry dated `logDate` (yyyy-MM-dd) with `logTime` (HH:mm); resolves its `time_entry_id`. */
  def createTimeEntry(entry: ZohoTimeEntryBody): Future[String] =
    request("POST", "/projects/timeentries", Nil, Some(entry.json)).flatMap(entryId("POST /projects/timeentries"))

  /** Makes sure the entry is not in Zoho; one Zoho no longer has is fine. */
  def deleteTimeEntry(timeEntryId: String): Future[Unit] =
    request("DELETE", s"/projects/timeentries/$timeEntryId", Nil, None).map(_ => ()).recover {
      case refusal: ZohoRefusal if refusal.status.contains(404) => ()
    }

/** A time entry as Zoho lists it: a date and `HH:mm` of logged time, no clock times. */
final case class ZohoExistingEntry(
  timeEntryId: String,
  date: String,
  logTime: String,
  taskName: String,
  userName: String,
  notes: String,
  billedStatus: String):
  def minutes: Long = ZohoEntries.minutesOf(logTime)

object ZohoExistingEntry:
  def encode(entries: Vector[ZohoExistingEntry]): String =
    js.JSON.stringify(js.Array(entries.map(e =>
      js.Dynamic.literal(
        "timeEntryId"  -> e.timeEntryId,
        "date"         -> e.date,
        "logTime"      -> e.logTime,
        "taskName"     -> e.taskName,
        "userName"     -> e.userName,
        "notes"        -> e.notes,
        "billedStatus" -> e.billedStatus
      )
    )*))

  /** The entries, or None when the text is not entries as [[encode]] writes them. */
  def decode(text: String): Option[Vector[ZohoExistingEntry]] =
    scala.util.Try(js.JSON.parse(text).asInstanceOf[js.Array[js.Dynamic]].toVector.map(e =>
      ZohoExistingEntry(
        str(e.timeEntryId),
        str(e.date),
        str(e.logTime),
        str(e.taskName),
        str(e.userName),
        str(e.notes),
        str(e.billedStatus)
      )
    )).toOption.filter(_.forall(e => e.timeEntryId.nonEmpty && e.date.nonEmpty))

final case class ZohoTimeEntryBody(
  projectId: String,
  taskId: String,
  userId: String,
  logDate: String,
  logTime: String,
  notes: String):
  def json: js.Dynamic =
    js.Dynamic.literal(
      "project_id"  -> projectId,
      "task_id"     -> taskId,
      "user_id"     -> userId,
      "log_date"    -> logDate,
      "log_time"    -> logTime,
      "is_billable" -> true,
      "notes"       -> notes
    )
