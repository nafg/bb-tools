package activitycore

class CommandEventTest extends munit.FunSuite:
  private val started   = CommandEvent("c1", "cd /repo && bb thread spawn --parent-self --prompt hi", at = 1000, completed = false)
  private val completed = started.copy(at = 3000, completed = true)

  test("a thread that starts while a spawn command runs was spawned by it"):
    assert(CommandEvent.spawnRunningAt(Seq(started, completed), 2000))

  test("a spawn command still running counts"):
    assert(CommandEvent.spawnRunningAt(Seq(started), 2000))

  test("a thread that starts before the command or after it ended was not spawned by it"):
    assert(!CommandEvent.spawnRunningAt(Seq(started, completed), 500))
    assert(!CommandEvent.spawnRunningAt(Seq(started, completed), 4000))

  test("a command that spawns nothing does not count"):
    assert(!CommandEvent.spawnRunningAt(Seq(started.copy(command = "bb thread list")), 2000))

  test("another command's end does not end the spawn"):
    assert(CommandEvent.spawnRunningAt(Seq(started, CommandEvent("c2", "ls", at = 1500, completed = true)), 2000))
