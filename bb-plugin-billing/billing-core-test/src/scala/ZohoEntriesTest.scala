package billingcore

class ZohoEntriesTest extends munit.FunSuite:
  test("minutes round up to whole minutes and then to the increment"):
    assertEquals(ZohoEntries.roundedUp(0, 1), 0L)
    assertEquals(ZohoEntries.roundedUp(1, 1), 1L)
    assertEquals(ZohoEntries.roundedUp(60_000, 1), 1L)
    assertEquals(ZohoEntries.roundedUp(61_000, 1), 2L)
    assertEquals(ZohoEntries.roundedUp(7 * 60_000, 6), 12L)
    assertEquals(ZohoEntries.roundedUp(12 * 60_000, 6), 12L)
    assertEquals(ZohoEntries.roundedUp(90 * 60_000 + 1, 15), 105L)

  /** The minutes billed by each of a day's sends, made one after another. */
  private def sends(increment: Int)(exactMs: Long*): Vector[Long] =
    exactMs.foldLeft((SentThatDay.nothing, Vector.empty[Long])) { case ((before, billed), ms) =>
      val minutes = ZohoEntries.billedMinutes(ms, before, increment)
      (SentThatDay(before.exactMs + ms, before.minutes + minutes), billed :+ minutes)
    }._2

  test("a day costs the same however many sends it goes out in"):
    assertEquals(sends(1)(605_000, 605_000), Vector(11L, 10L))
    assertEquals(sends(15)(300_000, 300_000, 300_000), Vector(15L, 0L, 0L))
    val random = scala.util.Random(1)
    for increment <- Seq(1, 6, 15); _ <- 1 to 200 do
      val parts = Vector.fill(1 + random.nextInt(8))(1L + random.nextInt(3_000_000))
      assertEquals(sends(increment)(parts*).sum, ZohoEntries.roundedUp(parts.sum, increment), clues(increment, parts))

  test("log_time is HH:mm"):
    assertEquals(ZohoEntries.logTime(5), "00:05")
    assertEquals(ZohoEntries.logTime(125), "02:05")

  test("notes are the thread title cut to Zoho's limit"):
    assertEquals(ZohoEntries.notes("  Fix the login bug  "), "Fix the login bug")
    val long = "x" * 600
    assertEquals(ZohoEntries.notes(long).length, 500)
    assert(ZohoEntries.notes(long).endsWith("…"))

  test("a day's lines read as sentences, not as sentences joined with semicolons"):
    assertEquals(
      ZohoEntries.joinLines(Vector("Drafted the routines.", " Reviewed the release  ", "", "Fixed it!")),
      "Drafted the routines. Reviewed the release. Fixed it!"
    )

  test("notes too long for Zoho end with the last whole sentence that fits, never in the middle of one"):
    val sentence = "Worked on the message delivery fix for the group chat. " // 55 characters
    val notes    = ZohoEntries.notes(sentence * 12)
    assertEquals(notes, (sentence * 9).trim)
    assert(notes.length <= 500)
    val words = ZohoEntries.notes("word " * 150)
    assert(words.length <= 500 && words.endsWith("word…"), words)
