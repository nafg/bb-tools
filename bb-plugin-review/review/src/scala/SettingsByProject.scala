package review

import reviewcore.{Hash, ProjectSettings}

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}

/** How each project's commits are reviewed.
  *
  * @param folder the plugin's, which has the defaults
  */
final class SettingsByProject(machines: Machines, folder: String)(using ExecutionContext):
  /** What was read before, by a hash of the defaults and the project's file, since reading starts a JVM. */
  private val cached = mutable.Map.empty[String, Future[Either[String, ProjectSettings]]]

  /** The settings on the branch `base`, which a commit goes to: one that changes them isn't reviewed by its own. Without a file there, the defaults. */
  def of(repo: Repo, base: String): Future[ProjectSettings] =
    machines.git(repo).texts(base, List(ProjectSettings.FileName)).flatMap { files =>
      val text = files.getOrElse(ProjectSettings.FileName, ProjectSettings.DefaultText)
      val key  = Hash.of(Fs.readFileSync(s"$folder/${ProjectSettings.DefaultsFileName}", "utf8") + text)
      cached.getOrElseUpdate(key, machines.readSettings(text, folder).andThen(result => if result.isFailure then cached -= key))
        .map(_.fold(problem => throw Refused(s"the settings of ${repo.name} on $base can't be read: $problem"), identity))
    }
