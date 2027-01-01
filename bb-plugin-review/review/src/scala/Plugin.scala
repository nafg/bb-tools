package review

import bbplugin.{BbApi, Dyn, StandardSchema}
import reviewcore.ProjectSettings

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.{JSExportTopLevel, JSImport}
import scala.util.{Failure, Success, Try}

given ExecutionContext = ExecutionContext.parasitic

private def json(value: js.Any): ujson.Value  = ujson.read(js.JSON.stringify(value))
private def native(value: ujson.Value): js.Any = js.JSON.parse(ujson.write(value))

@js.native
@JSImport("node:url", JSImport.Namespace)
private object Url extends js.Object:
  def fileURLToPath(url: js.Any): String = js.native

@JSExportTopLevel("default")
def plugin(bb: BbApi): Unit =
  // server.js is in the plugin's folder, beside what it needs at run time.
  val folder  = Url.fileURLToPath(js.Dynamic.newInstance(js.Dynamic.global.URL)(".", js.`import`.meta.url))
  val store   = Store(bb)
  val sockets = mutable.Set.empty[js.Dynamic]
  val machines  = Machines(bb, s"${folder}build-program")
  val checkouts = SideCheckouts(store, machines)
  def tell(message: ujson.Value): Unit =
    val text = ujson.write(message)
    sockets.foreach(s => Try(s.send(text)))
    // While a commit compiles there is a message for each step, and what waits for the user stays the same.
    if !message.obj.get("build").exists(b => b("state").str == "running") then bb.rpc.experimental_invalidateAll()

  // Where agents commit with the tools, and which checks are on

  val settings = bb.settings.define(
    js.Dynamic.literal(
      "where" -> js.Dynamic.literal(
        "type"        -> "string",
        "label"       -> "Where agents commit with the review tools",
        "description" -> "Project names and thread ids, separated by commas, or * for everywhere. Elsewhere agents aren't given the tools.",
        "default"     -> ""
      ),
      "checks" -> js.Dynamic.literal(
        "type"        -> "boolean",
        "label"       -> "Check commits",
        "description" -> s"Other models answer questions about each commit before it is made. A project's ${ProjectSettings.FileName} says which; without one, the plugin's ${ProjectSettings.DefaultsFileName}.",
        "default"     -> true
      )
    )
  )
  var where                          = Set.empty[String]
  var checking                       = false
  def names(value: js.Dynamic)       = Dyn.str(value).split(',').map(_.trim).filter(_.nonEmpty).toSet
  def read(values: js.Dynamic): Unit =
    where = names(values.where)
    checking = values.checks.asInstanceOf[Boolean]
  settings.get().toFuture.foreach(read)
  settings.onChange((now, _) => read(now))
  def isOn(thread: String, project: String) = where("*") || where(thread) || where(project)

  val projectSettings = SettingsByProject(machines, folder.stripSuffix("/"))
  val checks = Checks(
    store,
    Models(machines, atOnce = 8),
    (repo, base) => if checking then projectSettings.of(repo, base).map(_.questions) else Future.successful(Vector.empty),
    bb.log.warn(_)
  )

  lazy val builds: Builds = Builds(
    store,
    checkouts,
    machines,
    (repo, sha) => tell(ujson.Obj("repo" -> repo.id, "sha" -> sha, "build" -> commits.buildJson(repo, sha)))
  )
  lazy val commits: Commits = Commits(
    bb,
    store,
    machines,
    builds,
    projectSettings,
    checks,
    changed = (repo, sha) => tell(ujson.Obj("repo" -> repo.id, "commit" -> sha)),
    replaced = (repo, successors) => tell(ujson.Obj("repo" -> repo.id, "replaced" -> ujson.Obj.from(successors.view.mapValues(ujson.Str(_)))))
  )
  lazy val landing = Landing(bb, store, builds, machines, commits, landed = (repo, sha) => tell(ujson.Obj("repo" -> repo.id, "commit" -> sha)))
  lazy val concerns = Concerns(
    store,
    machines,
    commits,
    saved = { (repo, sha, key) =>
      tell(ujson.Obj("repo" -> repo.id, "ticks" -> List(key), "on" -> false))
      tell(ujson.Obj("repo" -> repo.id, "commit" -> sha))
    },
    reasked = (repo, sha) => tell(ujson.Obj("repo" -> repo.id, "commit" -> sha))
  )
  store.abandonBuilds()

  bb.agents.configure { context =>
    if isOn(Dyn.str(context.thread.id), Dyn.str(context.project.name)) then
      js.Dynamic.literal("tools" -> js.Array(Tools.ListName, Tools.CommitName, Tools.AmendName, Tools.BranchName, Tools.ConcernName, Tools.QuestionName, Tools.AnswerName, Tools.LandName), "skills" -> js.Array("review-page"), "instructions" -> Tools.Instructions)
    else js.Dynamic.literal("tools" -> js.Array[String](), "skills" -> js.Array[String]())
  }

  def answer(work: => Future[String]): Future[Either[String, String]] =
    Future.unit.flatMap(_ => work).map(Right(_)).recover {
      case e: Refused   => Left(e.getMessage)
      case e: GitFailed => Left(e.getMessage)
      case e: MachineFailed => Left(e.getMessage)
      case e            =>
        bb.log.error(s"${e.getMessage}\n${e.getStackTrace.take(12).mkString("\n")}")
        Left(e.toString)
    }

  def textIn(input: ujson.Value)(field: String) = input.obj.get(field).flatMap(_.strOpt).filter(_.nonEmpty)

  def listChanges(thread: String, input: ujson.Value) =
    val text = textIn(input)
    answer(commits.list(thread, text("folder"), text("amend"), text("commit")))

  def commit(input: ujson.Value) = answer {
    val request = Tools.commitRequest(input)
    commits.commit(request.id, request.explanation, request.trailers.getOrElse(Vector.empty), request.disagree)
  }

  def amend(input: ujson.Value) = answer {
    val request = Tools.amendRequest(input)
    commits.amend(request.id, request.explanation, request.trailers, request.disagree)
  }

  def checkBranch(thread: String, input: ujson.Value) =
    answer(commits.placeOf(thread, textIn(input)("folder")).flatMap(commits.checkBranch(_, Tools.disagreements(input))))

  def land(thread: String, input: ujson.Value) =
    def flag(field: String) = input.obj.get(field).flatMap(_.boolOpt).getOrElse(false)
    answer(landing.land(thread, textIn(input)("folder"), prepared = flag("prepared"), checkOnly = flag("check")))

  def numberIn(input: ujson.Value)(field: String) = input.obj.get(field).flatMap(n => n.numOpt.map(_.toInt).orElse(n.strOpt.flatMap(_.toIntOption)))

  def partIn(input: ujson.Value) =
    val text = textIn(input)
    Concerns.PartOfCommit(text("commit").getOrElse(throw Refused("which commit is it about?")), text("path"), numberIn(input)("line"))

  def ask(thread: String, input: ujson.Value) = answer {
    val question = Tools.question(input, js.Date.now())
    commits.placeOf(thread, textIn(input)("folder")).flatMap(concerns.ask(_, partIn(input), question))
  }

  def recordConcern(thread: String, input: ujson.Value) =
    // A session that is older than review_question sends its questions with this tool, marked as its own.
    if input.obj.get("own").flatMap(_.boolOpt).getOrElse(false) then ask(thread, input)
    else
      answer {
        val text = textIn(input)("text").getOrElse(throw Refused("what is the concern?"))
        commits.placeOf(thread, textIn(input)("folder")).flatMap(concerns.record(_, partIn(input), text))
      }

  def recordAnswer(input: ujson.Value) = answer {
    val id = numberIn(input)("question").getOrElse(throw Refused("which question is it? Give its number"))
    if input.obj.get("withdraw").flatMap(_.boolOpt).getOrElse(false) then concerns.withdraw(id)
    else concerns.answer(id, textIn(input)("text").getOrElse(""), numberIn(input)("choice"), None)
  }

  def tool(name: String, description: String, pending: String, completed: String, schema: ujson.Value)(
      run: (String, ujson.Value) => Future[Either[String, String]]
  ): Unit =
    bb.agents.registerTool(
      js.Dynamic.literal(
        "name"         -> name,
        "description"  -> description,
        "presentation" -> js.Dynamic.literal("label" -> js.Dynamic.literal("pending" -> pending, "completed" -> completed)),
        "parameters"   -> native(schema),
        "execute" -> js.Any.fromFunction2 { (input: js.Any, context: js.Dynamic) =>
          run(Dyn.str(context.threadId), json(input)).map {
            case Right(text)   => text: js.Any
            case Left(problem) =>
              js.Dynamic.literal("content" -> js.Array(js.Dynamic.literal("type" -> "text", "text" -> problem)), "isError" -> true): js.Any
          }.toJSPromise
        }
      )
    )

  tool(Tools.ListName, Tools.ListDescription, "Listing changes", "Listed changes", Tools.ListSchema)(listChanges)
  tool(Tools.CommitName, Tools.CommitDescription, "Committing", "Committed", Tools.CommitSchema)((_, input) => commit(input))

  tool(Tools.AmendName, Tools.AmendDescription, "Amending a commit", "Amended a commit", Tools.AmendSchema)((_, input) => amend(input))
  tool(Tools.BranchName, Tools.BranchDescription, "Checking the branch", "Checked the branch", Tools.BranchSchema)(checkBranch)
  tool(Tools.ConcernName, Tools.ConcernDescription, "Noting a concern", "Noted a concern", Tools.ConcernSchema)(recordConcern)
  tool(Tools.QuestionName, Tools.QuestionDescription, "Asking on the review page", "Asked on the review page", Tools.QuestionSchema)(ask)
  tool(Tools.AnswerName, Tools.AnswerDescription, "Noting an answer", "Noted an answer", Tools.AnswerSchema)((_, input) => recordAnswer(input))
  tool(Tools.LandName, Tools.LandDescription, "Landing commits", "Landed commits", Tools.LandSchema)(land)

  // The same from a shell, for an agent whose session began without the tools

  val usage =
    """bb review list [--amend COMMIT | --commit COMMIT] [--folder PATH]
      |bb review commit FILE   (the input of review_commit, as JSON)
      |bb review amend FILE    (the input of review_amend, as JSON)
      |bb review concern COMMIT TEXT [--path FILE] [--line NUMBER] [--folder PATH]  (puts on the page what the user said)
      |bb review ask FILE      (the input of review_question, as JSON)
      |bb review answer NUMBER [TEXT] [--choice NUMBER]  (keeps what the user answered to a question of yours)
      |bb review withdraw NUMBER      (takes back a question of yours)
      |bb review land [--check] [--prepared] [--folder PATH]
      |bb review schema        (what the JSON of commit, amend and ask has to be)
      |bb review build COMMIT [--folder PATH]  (compiles it again)
      |bb review check COMMIT [--folder PATH]  (asks the checks' questions about it that have no answer yet)
      |bb review branch [--folder PATH] [--disagree PROBLEM WHY]  (asks the checks' questions about the commits together)
      |bb review page          (the address of this thread's page)""".stripMargin

  bb.cli.register(
    js.Dynamic.literal(
      "name"    -> "review",
      "summary" -> "Commit with an explanation that the commit's review page shows",
      "commands" -> usage.linesIterator.map { line =>
        val command = line.stripPrefix("bb review ")
        js.Dynamic.literal("name" -> command.takeWhile(_ != ' '), "summary" -> command, "usage" -> line)
      }.toJSArray,
      "run" -> js.Any.fromFunction2 { (argv: js.Array[String], context: js.Dynamic) =>
        val thread = Dyn.str(context.threadId)
        def option(name: String, args: List[String]) = args.dropWhile(_ != name).drop(1).headOption
        val done = argv.toList match
          case _ if thread.isEmpty => Future.successful(Left("run this in a thread"))
          case "list" :: rest =>
            val input = ujson.Obj()
            option("--amend", rest).foreach(input("amend") = _)
            option("--commit", rest).foreach(input("commit") = _)
            option("--folder", rest).foreach(input("folder") = _)
            listChanges(thread, input)
          case (command @ ("commit" | "amend" | "ask")) :: file :: Nil =>
            val path = if file.startsWith("/") then file else s"${Dyn.str(context.cwd)}/$file"
            commits.machineOf(thread).flatMap(machines.textOf(_, path)).map(ujson.read(_)).transformWith {
              case Success(input) => command match
                case "commit" => commit(input)
                case "amend"  => amend(input)
                case _        => ask(thread, input)
              case Failure(e)     => Future.successful(Left(s"$path can't be read as JSON: ${e.getMessage}"))
            }
          case "answer" :: question :: rest =>
            val (options, words) = if rest.headOption.exists(!_.startsWith("--")) then (rest.tail, rest.head) else (rest, "")
            val input            = ujson.Obj("question" -> question, "text" -> words)
            option("--choice", options).foreach(input("choice") = _)
            recordAnswer(input)
          case "withdraw" :: question :: Nil => recordAnswer(ujson.Obj("question" -> question, "withdraw" -> true))
          case "concern" :: commit :: text :: rest =>
            val input = ujson.Obj("commit" -> commit, "text" -> text, "own" -> rest.contains("--own"))
            List("path", "line", "folder").foreach(name => option(s"--$name", rest).foreach(input(name) = _))
            recordConcern(thread, input)
          case "land" :: rest =>
            val input = ujson.Obj("check" -> rest.contains("--check"), "prepared" -> rest.contains("--prepared"))
            option("--folder", rest).foreach(input("folder") = _)
            land(thread, input)
          case "schema" :: Nil => Future.successful(Right(ujson.write(ujson.Obj("commit" -> Tools.CommitSchema, "amend" -> Tools.AmendSchema, "ask" -> Tools.QuestionSchema), indent = 2)))
          case "build" :: revision :: rest =>
            answer(commits.placeOf(thread, option("--folder", rest)).flatMap { place =>
              machines.git(place).resolve(revision).flatMap {
                case Some(sha) =>
                  builds.request(place, sha)
                  commits.pageAddress(place, sha).map(page => s"Compiling ${sha.take(10)}: $page")
                case None => throw Refused(s"there is no commit $revision")
              }
            })
          case "check" :: revision :: rest =>
            answer(commits.placeOf(thread, option("--folder", rest)).flatMap { place =>
              machines.git(place).resolve(revision).map(_.getOrElse(throw Refused(s"there is no commit $revision"))).flatMap(sha =>
                for
                  problems <- commits.check(place, sha)
                  page     <- commits.pageAddress(place, sha)
                yield (if problems.isEmpty then "The checks found nothing that is still open." else Checks.listing(problems)) + s"\n\nIts page: $page"
              )
            })
          case "branch" :: rest =>
            val input = ujson.Obj()
            option("--folder", rest).foreach(input("folder") = _)
            input("disagree") = ujson.Arr.from(rest.sliding(3).collect { case List("--disagree", problem, why) => ujson.Obj("problem" -> problem, "why" -> why) })
            checkBranch(thread, input)
          case "page" :: Nil =>
            answer(commits.pageAddress(thread))
          case _ => Future.successful(Left(usage))
        done.map {
          case Right(text)   => js.Dynamic.literal("exitCode" -> 0, "stdout" -> s"$text\n")
          case Left(problem) => js.Dynamic.literal("exitCode" -> 1, "stderr" -> s"$problem\n")
        }.toJSPromise
      }
    )
  )

  // The page

  def respond(status: Int, kind: String, body: String): js.Any =
    js.Dynamic.newInstance(js.Dynamic.global.Response)(
      body,
      js.Dynamic.literal("status" -> status, "headers" -> js.Dynamic.literal("content-type" -> s"$kind; charset=utf-8", "cache-control" -> "no-store"))
    )

  def route(method: String, path: String)(work: (String => String) => js.Dynamic => Future[ujson.Value]): Unit =
    bb.http.route(
      method,
      path,
      { (context: js.Dynamic) =>
        val query = (name: String) => Dyn.str(context.req.query(name))
        Future.unit.flatMap(_ => work(query)(context)).map(value => respond(200, "application/json", ujson.write(value))).recover {
          case e @ (_: Refused | _: GitFailed | _: MachineFailed) => respond(404, "application/json", ujson.write(ujson.Obj("error" -> e.getMessage)))
          case e =>
            bb.log.error(s"$path: ${e.getMessage}\n${e.getStackTrace.take(12).mkString("\n")}")
            respond(500, "application/json", ujson.write(ujson.Obj("error" -> e.toString)))
        }.toJSPromise
      }
    )

  bb.rpc.register(
    js.Dynamic.literal("unlanded" -> js.Dynamic.literal("input" -> StandardSchema.passthrough, "output" -> StandardSchema.passthrough)),
    js.Dynamic.literal("unlanded" -> js.Any.fromFunction1((input: js.Dynamic) => commits.unlandedJson(Dyn.str(input.thread)).map(native).toJSPromise))
  )

  def repo(id: String) = store.repo(id).getOrElse(throw Refused(s"there is no repository $id"))
  def sha(text: String) = if text.matches("[0-9a-f]{40,64}") then text else throw Refused(s"\"$text\" isn't a commit")

  bb.http.route("GET", "/page", (_: js.Dynamic) => respond(200, "text/html", Fs.readFileSync(s"${folder}page/index.html", "utf8")))
  route("GET", "/threads")(_ => _ => commits.threadsJson())
  route("GET", "/thread")(query => _ => commits.threadJson(query("thread")))
  route("GET", "/commit")(query => _ => commits.commitJson(repo(query("repo")), sha(query("commit"))))
  route("GET", "/file")(query => _ => commits.fileJson(repo(query("repo")), sha(query("commit")), query("path")))
  route("GET", "/symbol")(query => _ => commits.symbolJson(repo(query("repo")), sha(query("commit")), query("symbol")))
  route("POST", "/build")(query => _ =>
    store.places(query("thread")).find(_.folder == query("folder")).foreach(builds.request(_, sha(query("commit"))))
    Future.successful(ujson.Obj())
  )
  route("POST", "/check")(query => _ =>
    store.places(query("thread")).find(_.folder == query("folder")).fold(Future.unit)(commits.check(_, sha(query("commit"))).map(_ => ())).map(_ => ujson.Obj())
  )
  route("POST", "/check-branch")(query => _ =>
    store.places(query("thread")).find(_.folder == query("folder")).fold(Future.unit)(commits.checkBranch(_, Vector.empty).map(_ => ())).map(_ => ujson.Obj())
  )
  route("POST", "/land")(_ => context =>
    context.req.json().asInstanceOf[js.Promise[js.Dynamic]].toFuture.flatMap(body => landing.ask(Dyn.str(body.thread), Dyn.str(body.folder))).map(_ => ujson.Obj())
  )
  route("POST", "/concern")(_ => context =>
    context.req.json().asInstanceOf[js.Promise[js.Any]].toFuture.flatMap { body =>
      val input = json(body)
      concerns.send(input("thread").str, repo(input("repo").str), sha(input("commit").str), input("key").str, input("text").str)
    }.map(_ => ujson.Obj())
  )
  route("POST", "/answer")(_ => context =>
    context.req.json().asInstanceOf[js.Promise[js.Any]].toFuture.flatMap { body =>
      val input = json(body)
      concerns.answer(input("question").num.toInt, input("text").str, numberIn(input)("choice"), passOnTo = Some(input("thread").str))
    }.map(_ => ujson.Obj())
  )
  route("POST", "/tick")(_ => context =>
    context.req.json().asInstanceOf[js.Promise[js.Any]].toFuture.map { body =>
      val input = json(body)
      val keys  = input("keys").arr.map(_.str).toVector
      store.tick(repo(input("repo").str), keys, input("on").bool)
      tell(ujson.Obj("repo" -> input("repo"), "ticks" -> keys, "on" -> input("on")))
      ujson.Obj()
    }
  )

  bb.http.route("GET", "/shared.js", (_: js.Dynamic) => respond(200, "text/javascript", Fs.readFileSync(s"${folder}page/shared.js", "utf8")))
  bb.http.route("GET", "/highlight.js", (_: js.Dynamic) => respond(200, "text/javascript", Fs.readFileSync(s"${folder}node_modules/@highlightjs/cdn-assets/highlight.min.js", "utf8")))
  val workload = Workload(bb, store, machines)
  bb.http.route("GET", "/work", (_: js.Dynamic) => respond(200, "text/html", Fs.readFileSync(s"${folder}page/work.html", "utf8")))
  bb.http.route("GET", "/progress", (_: js.Dynamic) => respond(200, "text/html", Fs.readFileSync(s"${folder}page/progress.html", "utf8")))
  route("GET", "/status")(query => _ => workload.statusJson(query("thread")))
  route("POST", "/view")(_ => context =>
    context.req.json().asInstanceOf[js.Promise[js.Any]].toFuture.flatMap { body =>
      val input = json(body)
      val span  = input.obj.get("span").map(s => (s("id").str, s("start").num, s("end").num))
      workload.viewedJson(input("thread").str, span, input("since").num)
    }
  )
  route("GET", "/work-past-year")(query => _ => workload.pastYearJson(query("group")))
  route("POST", "/work-themes")(query => context =>
    context.req.json().asInstanceOf[js.Promise[js.Any]].toFuture.flatMap(body => workload.saveThemes(query("group"), json(body))).map(_ => ujson.Obj())
  )
  route("GET", "/work-open")(_ => _ => workload.openJson())
  route("GET", "/work-closed")(_ => _ => workload.closedJson())
  route("GET", "/work-brief")(query => _ => workload.briefJson(query("thread")))
  route("POST", "/work-steps")(_ => context =>
    context.req.json().asInstanceOf[js.Promise[js.Any]].toFuture.flatMap(body => workload.stepsJson(json(body)("threads").arr.map(_.str).toVector))
  )
  route("POST", "/work-worked")(_ => context =>
    context.req.json().asInstanceOf[js.Promise[js.Any]].toFuture.flatMap { body =>
      val input = json(body)
      workload.workedJson(input("threads").arr.map(_.str).toVector, input("since").num)
    }
  )
  route("POST", "/work-leave-out")(_ => context =>
    context.req.json().asInstanceOf[js.Promise[js.Any]].toFuture.flatMap { body =>
      val input = json(body)
      workload.leaveOut(input("thread").str, input("on").bool)
    }.map(_ => ujson.Obj())
  )

  bb.http.experimental_websocket(
    "/events",
    _ =>
      js.Dynamic.literal(
        "onOpen"  -> js.Any.fromFunction1((socket: js.Dynamic) => { val _ = sockets.add(socket) }),
        "onClose" -> js.Any.fromFunction1((socket: js.Dynamic) => { val _ = sockets.remove(socket) })
      )
  )

  bb.events.on(
    "thread.archived",
    payload => checkouts.threadEnded(Dyn.str(payload.thread.id)).failed.foreach(e => bb.log.warn(s"could not remove a side checkout: ${e.getMessage}"))
  )
  bb.background.schedule("remove-unused-checkouts", "17 4 * * *", () => checkouts.removeUnused().toJSPromise)

  // The end of a turn

  bb.events.on(
    "thread.idle",
    { payload =>
      val thread  = Dyn.str(payload.thread.id)
      val project = Dyn.str(payload.thread.projectId)
      val work = for
        projects <- Commits.projectNames(bb)
        name = projects.getOrElse(project, "")
        _ <- if !isOn(thread, name) then Future.unit else
          // Commits from before the tools were on there owe no explanation.
          val key = s"since:$project"
          bb.storage.kv.get(key).toFuture.flatMap { stored =>
            if Dyn.isDefined(stored) then commits.turnEnded(thread, stored.asInstanceOf[Double])
            else bb.storage.kv.set(key, js.Date.now()).toFuture
          }
      yield ()
      work.failed.foreach(e => bb.log.warn(s"could not go over thread $thread's commits: ${e.getMessage}"))
    }
  )
