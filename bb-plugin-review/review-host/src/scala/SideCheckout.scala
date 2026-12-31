package review

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** The plugin's own checkouts on this machine. */
object SideCheckout:
  // Not in the thread's storage: the home folder's cache is often on a larger disk, and what is there is known to be expendable.
  private def folderOf(name: String) = s"${Os.homedir()}/.cache/bb-plugin-review/$name"

  /** @see [[Calls.checkOut]] */
  def at(wanted: Calls.CheckOut, machine: Runner)(using ExecutionContext): Future[String] =
    val folder = folderOf(wanted.name)
    val checkedOut =
      if Fs.existsSync(s"$folder/.git") then Git(machine, folder)("checkout", "--quiet", "--force", "--detach", wanted.sha)
      else Git(machine, wanted.repo)("worktree", "add", "--quiet", "--force", "--detach", folder, wanted.sha)
    checkedOut.flatMap(_ => linkIncluded(Git(machine, wanted.worktree), folder)).map(_ => folder)

  /** Gives the checkout the files that git doesn't track but `.worktreeinclude` says every worktree needs, such as a build's settings. They
    * are linked, since they can hold passwords, which shouldn't be in one more place.
    */
  private def linkIncluded(from: Git, to: String)(using ExecutionContext): Future[Unit] =
    if !Fs.existsSync(s"${from.folder}/.worktreeinclude") then Future.unit
    else
      from("ls-files", "--others", "--ignored", "--exclude-from=.worktreeinclude", "-z").map(_.split('\u0000').filter(_.nonEmpty)).map(_.foreach { file =>
        if !Fs.existsSync(s"$to/$file") then
          Fs.mkdirSync(s"$to/${file.split('/').init.mkString("/")}", js.Dynamic.literal("recursive" -> true))
          // A link left from before may point to a file that is gone, which existsSync doesn't see.
          Fs.rmSync(s"$to/$file", js.Dynamic.literal("force" -> true))
          Fs.symlinkSync(s"${from.folder}/$file", s"$to/$file")
      })

  def remove(which: Calls.RemoveCheckout, machine: Runner)(using ExecutionContext): Future[Unit] =
    if !which.folder.startsWith(folderOf("")) then Future.failed(Exception(s"${which.folder} isn't one of the plugin's checkouts"))
    else
      // Twice forced, since a build leaves files git doesn't know, and a killed git may have left it locked.
      Git(machine, which.repo)("worktree", "remove", "--force", "--force", which.folder)
        .recover { case _: GitFailed => "" }
        // Git leaves the folder there when it doesn't know it as a worktree, for example because adding it was interrupted.
        .map(_ => Fs.rmSync(which.folder, js.Dynamic.literal("recursive" -> true, "force" -> true)))
