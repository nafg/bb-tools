package review

import bbplugin.StandardSchema
import reviewcore.{Diagnostic, Model, ProjectSettings}
import upickle.default.ReadWriter

import scala.scalajs.js

/** How far a build is, by module.
  *
  * @param problems how many the compiler has found so far
  */
final case class Progress(modules: Vector[(String, Option[Int])], problems: Int) derives ReadWriter

/** Something the plugin's part on a machine does when its server asks. */
final case class Call[I, O](name: String)(using val input: ReadWriter[I], val output: ReadWriter[O])

object Calls:
  /** @see [[Runner.run]] */
  val run = Call[Run, Finished]("run")
  final case class Run(program: String, args: Seq[String], stdin: String, env: Map[String, String]) derives ReadWriter
  /** @param out packed, see [[Packed]] */
  final case class Finished(code: Int, out: String, err: String) derives ReadWriter

  /** Counts the commits in each folder that haven't landed. A folder that isn't the top of a repository has none. */
  val countUnlanded = Call[Vector[Worktree], Vector[Unlanded]]("countUnlanded")
  /** @param base the branch its commits are going to, if that is known */
  final case class Worktree(folder: String, base: Option[String]) derives ReadWriter
  /** @param lastAt when the last was committed, in ISO form, if there is any */
  final case class Unlanded(commits: Int, lastAt: Option[String]) derives ReadWriter

  /** Asks a model to answer in the form of a JSON schema. */
  val ask = Call[Ask, ujson.Value]("ask")
  /** @param folder in the git repository that the model can read
    */
  final case class Ask(model: Model, prompt: String, schema: String, folder: String) derives ReadWriter

  /** Checks a commit out in a checkout of the plugin's own, made if it isn't there yet. Returns its folder. */
  val checkOut = Call[CheckOut, String]("checkOut")
  /** @param repo     the repository's common git folder
    * @param worktree has the files that git doesn't track but the checkout needs too
    * @param name     of the checkout, among all on the machine
    */
  final case class CheckOut(repo: String, worktree: String, name: String, sha: String) derives ReadWriter

  val removeCheckout = Call[RemoveCheckout, Unit]("removeCheckout")
  final case class RemoveCheckout(repo: String, folder: String) derives ReadWriter

  /** Compares the machine's copy of the build program to these files, by path and hash, and removes what isn't among them. Returns the paths
    * of those it needs.
    */
  val neededOfBuildProgram = Call[Vector[(String, String)], Vector[String]]("neededOfBuildProgram")
  /** Saves a file of the build program. */
  val saveOfBuildProgram = Call[ProgramFile, Unit]("saveOfBuildProgram")
  /** @param content in base64 */
  final case class ProgramFile(path: String, content: String) derives ReadWriter

  /** Compiles what is in a folder. Sends the signal [[progressSignal]] meanwhile. */
  val compile = Call[Compile, Compiled]("compile")
  /** @param id names this build in its signals */
  final case class Compile(id: String, folder: String) derives ReadWriter
  /** @param index packed [[reviewcore.IndexedFile]]s, one JSON object to a line, if everything compiled */
  final case class Compiled(result: Either[String, Boolean], diagnostics: Vector[Diagnostic], index: String) derives ReadWriter

  /** Reads a project's settings, or says what is wrong with them. Only for the server's own machine, where the plugin's folder is. */
  val readSettings = Call[ReadSettings, Either[String, ProjectSettings]]("readSettings")
  final case class ReadSettings(text: String, pluginFolder: String) derives ReadWriter

  val progressSignal = "progress"
  final case class BuildProgress(id: String, progress: Progress) derives ReadWriter

  /** What bb wants to know of the calls, on both sides. The values are JSON as text, in the field `json`. */
  val contract: js.Any = js.Dictionary(
    List(run, countUnlanded, ask, checkOut, removeCheckout, neededOfBuildProgram, saveOfBuildProgram, compile, readSettings)
      .map(c => c.name -> js.Dynamic.literal("input" -> StandardSchema.passthrough, "output" -> StandardSchema.passthrough))*
  )
  val signals: js.Any = js.Dictionary(progressSignal -> js.Dynamic.literal("payload" -> StandardSchema.passthrough))

/** Content made small enough for bb, which carries at most 8 MiB from a machine at once: compressed, in base64. */
object Packed:
  def apply(content: js.Dynamic): String  = Zlib.gzipSync(content).applyDynamic("toString")("base64").asInstanceOf[String]
  def content(packed: String): js.Dynamic = Zlib.gunzipSync(Buffer.from(packed, "base64"))
