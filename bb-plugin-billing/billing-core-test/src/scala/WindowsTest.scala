package billingcore

import activitycore.Window

class WindowsTest extends munit.FunSuite:
  private val Day                    = "2026-10-19"
  private def at(minutes: Int): Long = 1_000_000_000L + minutes * 60_000L
  private val hour                   = 60 * 60_000L

  test("a short window stays whole"):
    val w = Window("a", Day, at(0), at(50))
    assertEquals(Windows.subdivide(w, Seq(at(10), at(20)), hour), Vector(w))

  test("a long window is cut at the first message after each hour"):
    val w = Window("a", Day, at(0), at(200))
    assertEquals(
      Windows.subdivide(w, Seq(at(30), at(65), at(100), at(130), at(190)), hour),
      Vector(Window("a", Day, at(0), at(65)), Window("a", Day, at(65), at(130)), Window("a", Day, at(130), at(200)))
    )

  test("a long window without messages cannot be cut"):
    val w = Window("a", Day, at(0), at(200))
    assertEquals(Windows.subdivide(w, Nil, hour), Vector(w))
