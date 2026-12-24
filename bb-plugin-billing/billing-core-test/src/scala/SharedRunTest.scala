package billingcore

import munit.ScalaCheckSuite
import org.scalacheck.{Gen, Prop}

class SharedRunTest extends ScalaCheckSuite:
  private val threads = Set("a", "b", "c")

  /** A run of back-to-back stretches, some of each sent for `a` when `sent`. */
  private def runs(sent: Boolean): Gen[SharedRun] =
    for
      lengths <- Gen.choose(1, 5).flatMap(Gen.listOfN(_, Gen.choose(1L, 300_000L)))
      starts   = lengths.scanLeft(0L)(_ + _)
    yield
      val blocks = starts.zip(lengths).map { (start, length) =>
        val gone = if sent then Map("a" -> (length + 1) / 2) else Map.empty[String, Long]
        SharedBlock(OverlapBlock("2026-12-01", start, start + length, threads), Set("a", "b"), gone, 0, gone)
      }
      SharedRun.of(blocks).head

  private def decided(run: SharedRun, next: Option[Allocation]): Vector[SharedBlock] =
    val decisions = run.decide(next).map(d => d.key -> d.allocation).toMap
    run.blocks.map(b => b.decided(decisions(b.key)))

  property("a split of a run gives each thread exactly the time it was given, to the millisecond, and leaves none undecided"):
    val splits = for
      run    <- runs(sent = false)
      a      <- Gen.choose(0L, run.durationMs)
      b      <- Gen.choose(0L, run.durationMs - a)
      rest   <- Gen.option(Gen.const("c"))
    yield (run, a, b, rest)
    Prop.forAll(splits) { (run, a, b, rest) =>
      val split  = Allocation.split(run.durationMs, Map("a" -> a, "b" -> b), rest).toOption.get
      val blocks = decided(run, Some(split))
      def has(t: String) = blocks.map(_.shares.getOrElse(t, 0L)).sum
      val left   = run.durationMs - a - b
      assertEquals((has("a"), has("b")), (a, b))
      assertEquals((has("c"), blocks.map(_.nobodyMs).sum), if rest.isEmpty then (0L, left) else (left, 0L))
      assertEquals(blocks.map(_.undecidedMs).sum, 0L)
    }

  property("whatever is decided of a run, what was sent of it stays with the thread it was sent for"):
    val next = Gen.oneOf(None, Some(Allocation.Nobody), Some(Allocation.WholeTo("b")), Some(Allocation.WholeTo("a")))
    Prop.forAll(runs(sent = true), next) { (run, next) =>
      decided(run, next).foreach(b => assert(b.shares.getOrElse("a", 0L) >= b.sentFor("a")))
    }

  property("each decision of a run is made on its stretch as the run has it"):
    val next = Gen.oneOf(None, Some(Allocation.Nobody), Some(Allocation.Portions(Map("b" -> 1L), nobodyMs = 0)))
    Prop.forAll(runs(sent = true), next) { (run, next) =>
      run.decide(next).foreach(d => assertEquals(d.seen, run.blocks.find(_.key == d.key).map(_.seen)))
    }

  test("stretches are run together only where they touch, with the same threads divided the same way"):
    def block(start: Long, end: Long, of: Set[String] = threads) =
      SharedBlock(OverlapBlock("2026-12-01", start, end, of), Set("a"), Map.empty, 0, Map.empty)
    val runs = SharedRun.of(Vector(
      block(0, 10),
      block(10, 20),
      block(20, 30).decided(Some(Allocation.WholeTo("a"))),
      block(30, 40, Set("a", "b")),
      block(50, 60, Set("a", "b"))
    ))
    assertEquals(runs.map(r => (r.start, r.end)), Vector((0L, 20L), (20L, 30L), (30L, 40L), (50L, 60L)))
