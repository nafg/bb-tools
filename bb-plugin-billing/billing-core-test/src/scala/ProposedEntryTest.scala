package billingcore

import activitycore.Window

class ProposedEntryTest extends munit.FunSuite:
  /** An entry of one stretch, from second `start` to second `end` of the day. */
  private def entry(notes: String, start: Long, end: Long, day: String = "2026-10-19"): ProposedEntry =
    ProposedEntry(Vector(Window("a", day, start * 1000, end * 1000)), (end - start) * 1000, notes)

  private def joined(entries: ProposedEntry*): Vector[(String, Long)] =
    ProposedEntry.joinSlivers(entries.toVector).map(e => (e.notes, e.exactMs / 1000))

  test("an entry under a minute joins the nearest long enough one, which says what it was too"):
    assertEquals(
      joined(entry("Added search.", 0, 600), entry("Checked it", 5000, 5040), entry("Read mail.", 5050, 5060), entry("Fixed printing.", 5400, 6000)),
      Vector("Added search." -> 600L, "Fixed printing. Read mail. Checked it." -> 650L)
    )

  test("entries of a minute, and a short one alone on its day, stay as they are"):
    val entries = Vector(entry("Added search.", 0, 60), entry("Fixed printing.", 60, 120), entry("Checked it.", 0, 40, "2026-10-20"))
    assertEquals(ProposedEntry.joinSlivers(entries), entries)

  test("a day of nothing but short entries becomes one"):
    assertEquals(joined(entry("One.", 0, 20), entry("Two.", 100, 120)), Vector("Two. One." -> 40L))

  test("an entry with no billable time leaves its notes behind"):
    val none = entry("Someone else's.", 700, 900).copy(exactMs = 0)
    assertEquals(joined(entry("Added search.", 0, 600), none), Vector("Added search." -> 600L))

  test("a short entry stays apart rather than have notes cut or lost"):
    val entries = Vector(entry("x" * 495 + ".", 0, 600), entry("Checked it.", 700, 740))
    assertEquals(ProposedEntry.joinSlivers(entries), entries)

  test("no stretch or time is lost, whatever is joined"):
    val random = scala.util.Random(1)
    for _ <- 1 to 200 do
      val entries = Vector.tabulate(1 + random.nextInt(8))(i => entry(s"Work $i.", i * 1000L, i * 1000L + random.nextInt(150)))
      val after   = ProposedEntry.joinSlivers(entries)
      assertEquals(after.flatMap(_.windows).toSet, entries.flatMap(_.windows).toSet)
      assertEquals(after.map(_.exactMs).sum, entries.map(_.exactMs).sum)
      assert(after.size == 1 || after.forall(_.exactMs >= 60_000), clues(entries, after))
