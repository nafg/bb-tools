package reviewbuild

import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit
import scala.util.Try

/** The server that Mill leaves running in a project's folder, which can keep several GB of memory.
  *
  * @param connections how many programs are using it
  */
final case class MillServer(pid: Long, connections: Int)

object MillServer:
  /** The one that runs in `root`. None if there isn't one, or if that version of Mill keeps no record of its server's state. */
  def in(root: Path): Option[MillServer] =
    // Mill doesn't always remove the file when the server ends.
    Try(ujson.read(Files.readString(root.resolve("out/mill-daemon/daemonState.json")))).toOption
      .flatMap(state => Try(MillServer(state("pid").num.toLong, state("activeConnections").num.toInt)).toOption)
      .filter(server => ProcessHandle.of(server.pid).isPresent)

  /** Stops the server in `root`, unless a program still uses it after a few seconds.
    *
    * @param mill the command that runs Mill there
    * @param keep a server to leave alone
    */
  def stop(root: Path, mill: String, keep: Option[MillServer]): Unit =
    val idle = Iterator.continually(in(root).filter(server => !keep.exists(_.pid == server.pid))).take(10).map { found =>
      if found.exists(_.connections > 0) then Thread.sleep(500)
      found
    }.find(_.forall(_.connections == 0)).flatten
    if idle.isDefined then
      val stopping = ProcessBuilder(mill, "shutdown").directory(root.toFile).redirectErrorStream(true).redirectOutput(ProcessBuilder.Redirect.DISCARD).start()
      if !stopping.waitFor(30, TimeUnit.SECONDS) then stopping.destroy()
