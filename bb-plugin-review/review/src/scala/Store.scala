package review

import bbplugin.{BbApi, SqliteDb}
import reviewcore.*
import upickle.default.{ReadWriter, read, write}

import scala.scalajs.js

/** A repository's common git folder, named in addresses by a short id.
  *
  * @param machine where it is, as [[Machines]] names it
  */
final case class Repo(id: String, folder: String, machine: Option[String]):
  def name: String = folder.stripSuffix("/.git").split('/').last

/** Where a thread commits.
  *
  * @param base the branch its commits are going to
  */
final case class Place(thread: String, repo: Repo, folder: String, base: String)

enum BuildState(val name: String):
  case Queued   extends BuildState("queued")
  case Running  extends BuildState("running")
  case Passed   extends BuildState("passed")
  case Failed   extends BuildState("failed")

  /** It didn't run, or what it found doesn't belong to the commit. */
  case Unknown  extends BuildState("unknown")

/** @param why what went wrong when there is no result */
final case class Build(state: BuildState, why: String, diagnostics: Vector[Diagnostic])

/** What the user isn't happy with in a commit.
  *
  * @param key the block it is about, or the commit's message, as ticks name them
  */
final case class Concern(key: String, text: String, at: Double) derives ReadWriter

/** What an agent asks the user about a commit: about something that may go wrong, something to choose, or both.
  *
  * @param key       the block it was asked about, or the commit's message, as ticks name them. The commit may have changed since, and not have it.
  * @param path      the file it was asked about; the commit as a whole otherwise
  * @param withdrawn whether the agent has taken it back
  */
final case class AgentQuestion(
    key: String,
    path: Option[String],
    text: String,
    at: Double,
    bug: Option[AgentQuestion.Bug] = None,
    decision: Option[AgentQuestion.Decision] = None,
    answer: Option[AgentQuestion.UserAnswer] = None,
    withdrawn: Boolean = false
) derives ReadWriter

object AgentQuestion:
  /** @param steps    exactly what to do to see it
    * @param happens  what is seen after the last step
    * @param expected what should be seen instead
    * @param tried    whether the agent did the steps and saw it, rather than only reading the code
    */
  final case class Bug(steps: Vector[String], happens: String, expected: String, tried: Boolean) derives ReadWriter

  /** What the agent wants the user to choose.
    *
    * @param pick the number of the choice that the agent would make, from 1
    */
  final case class Decision(choices: Vector[Decision.Choice], pick: Int, why: String) derives ReadWriter

  object Decision:
    /** @param noticed what would be different for someone if it is this one, whether good or bad */
    final case class Choice(title: String, noticed: Vector[Choice.Noticed] = Vector.empty) derives ReadWriter

    object Choice:
      final case class Noticed(who: String, what: String) derives ReadWriter

  /** What the user said.
    *
    * @param choice the number of the choice they took, from 1, if it is one of those there were
    */
  final case class UserAnswer(text: String, choice: Option[Int], at: Double) derives ReadWriter

/** A place in the code where a symbol is written; `line` counts from 0. */
final case class Mention(path: String, occurrence: Occurrence)

final class Store(bb: BbApi):
  private val db: SqliteDb = bb.storage.database()

  // Append only: a statement's position is its migration's id.
  bb.storage.migrate(
    db,
    js.Array(
      """CREATE TABLE repo (id TEXT PRIMARY KEY, folder TEXT NOT NULL)""",
      """CREATE TABLE place (thread TEXT NOT NULL, folder TEXT NOT NULL, repo TEXT NOT NULL, base TEXT NOT NULL, at INTEGER NOT NULL,
        |PRIMARY KEY (thread, folder))""".stripMargin,
      """CREATE TABLE explanation (repo TEXT NOT NULL, sha TEXT NOT NULL, thread TEXT NOT NULL, json TEXT NOT NULL, message TEXT NOT NULL,
        |at INTEGER NOT NULL, PRIMARY KEY (repo, sha))""".stripMargin,
      """CREATE INDEX explanation_message ON explanation (repo, message)""",
      """CREATE TABLE asked (repo TEXT NOT NULL, sha TEXT NOT NULL, PRIMARY KEY (repo, sha))""",
      """CREATE TABLE tick (repo TEXT NOT NULL, key TEXT NOT NULL, at INTEGER NOT NULL, PRIMARY KEY (repo, key))""",
      """CREATE TABLE build (repo TEXT NOT NULL, sha TEXT NOT NULL, state TEXT NOT NULL, why TEXT NOT NULL, diagnostics TEXT NOT NULL,
        |at INTEGER NOT NULL, PRIMARY KEY (repo, sha))""".stripMargin,
      // A file's names, shared by all the commits in which the file and the meaning of its names are the same.
      """CREATE TABLE names (id INTEGER PRIMARY KEY, key TEXT NOT NULL UNIQUE, occurrences TEXT NOT NULL)""",
      """CREATE TABLE mention (symbol TEXT NOT NULL, names INTEGER NOT NULL, defines INTEGER NOT NULL, PRIMARY KEY (symbol, names)) WITHOUT ROWID""",
      """CREATE TABLE commit_names (repo TEXT NOT NULL, sha TEXT NOT NULL, path TEXT NOT NULL, names INTEGER NOT NULL,
        |PRIMARY KEY (repo, sha, path)) WITHOUT ROWID""".stripMargin,
      """CREATE TABLE checkout (folder TEXT PRIMARY KEY, repo TEXT NOT NULL, used INTEGER NOT NULL)""",
      """CREATE TABLE warned (repo TEXT NOT NULL, path TEXT NOT NULL, content TEXT NOT NULL, diagnostics TEXT NOT NULL,
        |PRIMARY KEY (repo, path, content)) WITHOUT ROWID""".stripMargin,
      """CREATE TABLE answer (repo TEXT NOT NULL, key TEXT NOT NULL, json TEXT NOT NULL, at INTEGER NOT NULL, PRIMARY KEY (repo, key))""",
      """CREATE TABLE problem (repo TEXT NOT NULL, id TEXT NOT NULL, json TEXT NOT NULL, at INTEGER NOT NULL, PRIMARY KEY (repo, id))""",
      """ALTER TABLE repo ADD COLUMN machine TEXT""",
      // Two machines can have checkouts in folders of the same name.
      """ALTER TABLE checkout RENAME TO checkout_by_folder""",
      """CREATE TABLE checkout (folder TEXT NOT NULL, repo TEXT NOT NULL, used INTEGER NOT NULL, PRIMARY KEY (repo, folder))""",
      """INSERT INTO checkout SELECT folder, repo, used FROM checkout_by_folder""",
      """DROP TABLE checkout_by_folder""",
      """CREATE TABLE concern (id INTEGER PRIMARY KEY, repo TEXT NOT NULL, key TEXT NOT NULL, json TEXT NOT NULL)""",
      """CREATE INDEX concern_key ON concern (repo, key)""",
      """CREATE TABLE branch_answer (repo TEXT NOT NULL, folder TEXT NOT NULL, question TEXT NOT NULL, json TEXT NOT NULL, at INTEGER NOT NULL,
        |PRIMARY KEY (repo, folder, question))""".stripMargin,
      """CREATE TABLE agent_question (id INTEGER PRIMARY KEY, repo TEXT NOT NULL, sha TEXT NOT NULL, json TEXT NOT NULL)""",
      """CREATE INDEX agent_question_commit ON agent_question (repo, sha)"""
    )
  )

  private def run(sql: String, params: js.Any*): Unit                = { val _ = db.prepare(sql).run(params*) }
  private def one(sql: String, params: js.Any*): Option[js.Dynamic]  = db.prepare(sql).get(params*).toOption
  private def all(sql: String, params: js.Any*): Vector[js.Dynamic]  = db.prepare(sql).all(params*).toVector
  private def now: Double                                            = js.Date.now()
  private def text(value: js.Dynamic): String                        = value.asInstanceOf[String]

  private def together(work: => Unit): Unit =
    run("BEGIN IMMEDIATE")
    try
      work
      run("COMMIT")
    catch
      case e: Throwable =>
        run("ROLLBACK")
        throw e

  // Repositories and places

  def repoOf(folder: String, machine: Option[String]): Repo =
    val repo = Repo(Hash.of(machine.fold("")(_ + ":") + folder).take(10), folder, machine)
    run("INSERT OR IGNORE INTO repo VALUES (?, ?, ?)", repo.id, repo.folder, machine.orNull)
    repo

  private def repoIn(r: js.Dynamic)     = Repo(text(r.id), text(r.folder), Option(text(r.machine)))
  def repo(id: String): Option[Repo] = one("SELECT * FROM repo WHERE id = ?", id).map(repoIn)

  def save(place: Place): Unit =
    run(
      "INSERT INTO place VALUES (?, ?, ?, ?, ?) ON CONFLICT DO UPDATE SET repo = excluded.repo, base = excluded.base, at = excluded.at",
      place.thread, place.folder, place.repo.id, place.base, now
    )

  private def placeOf(r: js.Dynamic) = Place(text(r.thread), Repo(text(r.repo), text(r.common), Option(text(r.machine))), text(r.folder), text(r.base))
  private val Places = "SELECT place.*, repo.folder AS common, repo.machine FROM place JOIN repo ON repo.id = place.repo"

  /** In the order in which the thread first used them. */
  def places(thread: String): Vector[Place] = all(s"$Places WHERE thread = ? ORDER BY place.rowid", thread).map(placeOf)

  /** The latest first. */
  def allPlaces: Vector[Place] = all(s"$Places ORDER BY at DESC").map(placeOf)

  // Side checkouts

  def useCheckout(folder: String, repo: Repo): Unit = run("INSERT OR REPLACE INTO checkout VALUES (?, ?, ?)", folder, repo.id, now)
  def forgetCheckout(repo: Repo, folder: String): Unit = run("DELETE FROM checkout WHERE repo = ? AND folder = ?", repo.id, folder)

  /** Each side checkout with its repository and when it was last used. */
  def checkouts: Vector[(String, Repo, Double)] =
    all("SELECT checkout.folder, used, repo.id, repo.folder AS common, machine FROM checkout JOIN repo ON repo.id = checkout.repo")
      .map(r => (text(r.folder), Repo(text(r.id), text(r.common), Option(text(r.machine))), r.used.asInstanceOf[Double]))

  // Explanations

  def explanation(repo: Repo, sha: String): Option[Explanation] =
    one("SELECT json FROM explanation WHERE repo = ? AND sha = ?", repo.id, sha).map(r => read[Explanation](text(r.json)))

  /** The commits with the message that have an explanation, the last explained first. */
  def explanationsFor(repo: Repo, message: String): Vector[(String, Explanation)] =
    all("SELECT sha, json FROM explanation WHERE repo = ? AND message = ? ORDER BY at DESC", repo.id, message)
      .map(r => text(r.sha) -> read[Explanation](text(r.json)))

  def save(repo: Repo, sha: String, thread: String, message: String, explanation: Explanation): Unit =
    run("INSERT OR REPLACE INTO explanation VALUES (?, ?, ?, ?, ?, ?)", repo.id, sha, thread, write(explanation), message, now)

  /** The commits the thread explained, the oldest first, whether or not they still exist. */
  def explainedBy(thread: String, repo: Repo): Vector[String] =
    all("SELECT sha FROM explanation WHERE thread = ? AND repo = ? ORDER BY at", thread, repo.id).map(r => text(r.sha))

  /** Notes that the thread is being asked to explain a commit; false when it already was. */
  def ask(repo: Repo, sha: String): Boolean =
    db.prepare("INSERT OR IGNORE INTO asked VALUES (?, ?)").run(repo.id, sha).changes.asInstanceOf[Double] > 0

  // Ticks

  def ticked(repo: Repo, keys: Iterable[String]): Set[String] =
    val statement = db.prepare("SELECT 1 FROM tick WHERE repo = ? AND key = ?")
    keys.filter(k => statement.get(repo.id, k).isDefined).toSet

  def tick(repo: Repo, keys: Iterable[String], on: Boolean): Unit = together {
    keys.foreach(k => if on then run("INSERT OR IGNORE INTO tick VALUES (?, ?, ?)", repo.id, k, now) else run("DELETE FROM tick WHERE repo = ? AND key = ?", repo.id, k))
  }

  // Concerns

  def concerns(repo: Repo, keys: Iterable[String]): Vector[Concern] =
    // Skips the rows from before the table agent_question, which are agents' questions.
    val ofUser = "SELECT json FROM concern WHERE repo = ? AND key = ? AND json_extract(json, '$.fromAgent') IS NOT 1 ORDER BY id"
    keys.toVector.distinct.flatMap(k => all(ofUser, repo.id, k)).map(r => read[Concern](text(r.json)))

  /** What there is a concern with isn't ticked any more. */
  def save(repo: Repo, concern: Concern): Unit =
    run("INSERT INTO concern (repo, key, json) VALUES (?, ?, ?)", repo.id, concern.key, write(concern))
    tick(repo, List(concern.key), on = false)

  // Agents' questions

  /** What was asked about a commit, each with its number, without what was withdrawn. */
  def agentQuestions(repo: Repo, sha: String): Vector[(Int, AgentQuestion)] =
    all("SELECT id, json FROM agent_question WHERE repo = ? AND sha = ? ORDER BY id", repo.id, sha)
      .map(r => r.id.asInstanceOf[Double].toInt -> read[AgentQuestion](text(r.json))).filterNot(_._2.withdrawn)

  /** The question with that number, with the repository and the commit it is about. */
  def agentQuestion(id: Int): Option[(Repo, String, AgentQuestion)] =
    one("SELECT repo, sha, json FROM agent_question WHERE id = ?", id).flatMap(r => repo(text(r.repo)).map((_, text(r.sha), read[AgentQuestion](text(r.json)))))

  /** Keeps a new question, and returns its number. */
  def save(repo: Repo, sha: String, question: AgentQuestion): Int =
    db.prepare("INSERT INTO agent_question (repo, sha, json) VALUES (?, ?, ?)").run(repo.id, sha, write(question)).lastInsertRowid.asInstanceOf[Double].toInt

  def updateAgentQuestion(id: Int, question: AgentQuestion): Unit = run("UPDATE agent_question SET json = ? WHERE id = ?", write(question), id)

  /** Takes the questions about a commit over to the one it has become. */
  def moveAgentQuestions(repo: Repo, from: String, to: String): Unit = run("UPDATE agent_question SET sha = ? WHERE repo = ? AND sha = ?", to, repo.id, from)

  // Checks

  /** @param key what the answer is about, from [[Candidate.key]] */
  def answer(repo: Repo, key: String): Option[Answer] =
    one("SELECT json FROM answer WHERE repo = ? AND key = ?", repo.id, key).map(r => read[Answer](text(r.json)))

  def saveAnswer(repo: Repo, key: String, answer: Answer): Unit = together {
    run("INSERT OR REPLACE INTO answer VALUES (?, ?, ?, ?)", repo.id, key, write(answer), now)
    answer.problems.foreach(p => run("INSERT OR REPLACE INTO problem VALUES (?, ?, ?, ?)", repo.id, p.id, write(p), now))
  }

  /** A problem that a check found, even if the commit it was in has changed since. */
  def problem(repo: Repo, id: String): Option[Problem] =
    one("SELECT json FROM problem WHERE repo = ? AND id = ?", repo.id, id).map(r => read[Problem](text(r.json)))

  /** The last answer to the question with that name about the branch in the place's worktree. */
  def branchAnswer(place: Place, question: String): Option[BranchAnswer] =
    one("SELECT json FROM branch_answer WHERE repo = ? AND folder = ? AND question = ?", place.repo.id, place.folder, question).map(r => read[BranchAnswer](text(r.json)))

  def saveBranchAnswer(place: Place, question: String, answer: BranchAnswer): Unit =
    run("INSERT OR REPLACE INTO branch_answer VALUES (?, ?, ?, ?, ?)", place.repo.id, place.folder, question, write(answer), now)

  // Builds

  def build(repo: Repo, sha: String): Option[Build] =
    one("SELECT * FROM build WHERE repo = ? AND sha = ?", repo.id, sha).map { r =>
      Build(BuildState.values.find(_.name == text(r.state)).getOrElse(BuildState.Unknown), text(r.why), read[Vector[Diagnostic]](text(r.diagnostics)))
    }

  def save(repo: Repo, sha: String, build: Build): Unit =
    run("INSERT OR REPLACE INTO build VALUES (?, ?, ?, ?, ?, ?)", repo.id, sha, build.state.name, build.why, write(build.diagnostics), now)

  /** The commit's warnings, given those of the files the compiler has just compiled. It says nothing about a file it had compiled before, so
    * that file's warnings are the ones it gave then.
    *
    * @param files the commit's files, each with the id of its content
    */
  def allWarnings(repo: Repo, files: Map[String, String], justGiven: Vector[Diagnostic]): Vector[Diagnostic] =
    val fresh = justGiven.groupBy(_.path)
    together {
      for (path, diagnostics) <- fresh; content <- files.get(path) do
        run("INSERT OR REPLACE INTO warned VALUES (?, ?, ?, ?)", repo.id, path, content, write(diagnostics))
    }
    val earlier = all("SELECT path, content, diagnostics FROM warned WHERE repo = ?", repo.id)
      .filter(r => !fresh.contains(text(r.path)) && files.get(text(r.path)).contains(text(r.content)))
    justGiven ++ earlier.flatMap(r => read[Vector[Diagnostic]](text(r.diagnostics)))

  /** Builds that were waiting or running when the plugin was last stopped have no one left to finish them. */
  def abandonBuilds(): Unit =
    run("UPDATE build SET state = ?, why = ? WHERE state IN (?, ?)", BuildState.Unknown.name, "bb restarted before it finished", BuildState.Queued.name, BuildState.Running.name)

  // Names

  def saveNames(repo: Repo, sha: String, files: Vector[IndexedFile]): Unit = together {
    run("DELETE FROM commit_names WHERE repo = ? AND sha = ?", repo.id, sha)
    files.foreach { file =>
      val id = one("SELECT id FROM names WHERE key = ?", file.key).map(_.id).getOrElse {
        val written = file.occurrences.map(o => o.copy(symbol = Symbols.written(o.symbol)))
        val id      = db.prepare("INSERT INTO names (key, occurrences) VALUES (?, ?)").run(file.key, write(written)).lastInsertRowid
        written.filter(_.symbol.nonEmpty).groupMapReduce(_.symbol)(_.defines)(_ || _).foreach { (symbol, defines) =>
          run("INSERT INTO mention VALUES (?, ?, ?)", symbol, id, if defines then 1 else 0)
        }
        id
      }
      run("INSERT INTO commit_names VALUES (?, ?, ?, ?)", repo.id, sha, file.path, id)
    }
  }

  /** Gives a commit the compile result and the names of another that has the same files. */
  def copyCompiled(repo: Repo, from: String, to: String): Unit = together {
    run("INSERT OR REPLACE INTO build SELECT repo, ?, state, why, diagnostics, at FROM build WHERE repo = ? AND sha = ?", to, repo.id, from)
    run("INSERT OR REPLACE INTO commit_names SELECT repo, ?, path, names FROM commit_names WHERE repo = ? AND sha = ?", to, repo.id, from)
  }

  def names(repo: Repo, sha: String, path: String): Vector[Occurrence] =
    one("SELECT occurrences FROM names JOIN commit_names ON names = id WHERE repo = ? AND sha = ? AND path = ?", repo.id, sha, path)
      .fold(Vector.empty)(r => read[Vector[Occurrence]](text(r.occurrences)))

  def mentions(repo: Repo, sha: String, symbol: String): Vector[Mention] =
    all(
      """SELECT path, occurrences FROM mention JOIN commit_names USING (names) JOIN names ON names.id = commit_names.names
        |WHERE symbol = ? AND repo = ? AND sha = ? ORDER BY path""".stripMargin,
      symbol, repo.id, sha
    ).flatMap(r => read[Vector[Occurrence]](text(r.occurrences)).filter(_.symbol == symbol).map(Mention(text(r.path), _)))

  /** The files that define something directly in the package, whose symbol ends in a slash. */
  def filesIn(repo: Repo, sha: String, pkg: String): Vector[String] =
    all(
      """SELECT DISTINCT path FROM mention JOIN commit_names USING (names)
        |WHERE defines = 1 AND symbol > ? AND symbol < ? AND instr(substr(symbol, ?), '/') = 0
        |AND repo = ? AND sha = ? ORDER BY path""".stripMargin,
      pkg, s"$pkg\uffff", pkg.length + 1, repo.id, sha
    ).map(r => text(r.path))
