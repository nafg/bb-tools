package reviewbuild

import reviewcore.*

import java.nio.file.{Files, Path}

/** Compiles the project in `folder` through its build tool's build server, with SemanticDB on, and writes an [[IndexedFile]] for each source
  * file, one JSON object to a line, to `index`. Prints [[BuildEvent]]s.
  *
  * `command` starts the build server; without one it is found from the project's files.
  */
@main def main(folder: String, index: String, command: String*): Unit =
  // Whatever a library prints must not end up between the events.
  val events = System.out
  System.setOut(System.err)
  def emit(event: BuildEvent): Unit = events.synchronized {
    events.println(upickle.default.write(event))
    events.flush()
  }
  val root = Path.of(folder).toRealPath()
  val exit =
    try
      val outcome = BuildServer.compile(root, if command.isEmpty then BuildServer.find(root) else command.toList, emit)
      val files   = SemanticDb.read(root, outcome.semanticDbFolders)
      val out     = Files.newBufferedWriter(Path.of(index))
      try files.foreach { f => out.write(upickle.default.write(f)); out.newLine() }
      finally out.close()
      emit(BuildEvent.Done(outcome.ok, files.length))
      0
    catch
      case e: Exception =>
        e.printStackTrace()
        emit(BuildEvent.Failed(Option(e.getMessage).getOrElse(e.toString)))
        1
  // The build server's connection has threads that would keep the program running.
  System.exit(exit)
