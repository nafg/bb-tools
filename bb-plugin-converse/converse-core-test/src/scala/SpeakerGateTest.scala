package conversecore

class SpeakerGateTest extends munit.FunSuite:
  private val Threshold = 0.3

  /** 3 s windows a second apart, as the speaker service makes them, with
    * these matches; all loud enough to judge.
    */
  private def windows(matches: Double*): Seq[SpeakerWindow] =
    matches.zipWithIndex.map((m, i) => SpeakerWindow(Span(i, i + 3.0), -20, m))

  private def verdict(ws: Seq[SpeakerWindow], duration: Double) = SpeakerGate.verdict(ws, duration, Threshold)

  test("the user's voice throughout is kept"):
    assertEquals(verdict(windows(0.71, 0.74, 0.76, 0.70, 0.83, 0.81, 0.73), 9.0), SpeakerVerdict.Kept)

  // "And I don't and I guess if you can't put the link in the consulting
  // application, just email me the link": someone else, nearby.
  test("someone else's voice throughout is set aside"):
    assertEquals(verdict(windows(0.08, 0.05, 0.08, 0.13, 0.13, 0.08, 0.09, 0.08), 10.7), SpeakerVerdict.SetAside)

  // Recording a5c999a5: 11 s of another voice, then the user.
  test("another voice before the user's is cut out, and the user's words are kept"):
    val ws = windows(0.16, 0.15, 0.12, 0.12, 0.11, 0.06, 0.13, 0.15, 0.19, 0.10, 0.05, 0.58, 0.58, 0.58, 0.50, 0.23,
      0.27, 0.60, 0.63, 0.59, 0.35)
    assertEquals(verdict(ws, 23.2), SpeakerVerdict.Cut(List(Span(11, 23.2)), List(Span(0, 11))))

  test("a window or two that match poorly amid the user's speech are not cut"):
    assertEquals(verdict(windows(0.6, 0.58, 0.23, 0.27, 0.6, 0.63), 8.0), SpeakerVerdict.Kept)

  test("another voice for less than the shortest stretch worth cutting is kept"):
    // Only the piece from 4 to 5 s is under low-matching windows alone.
    assertEquals(verdict(windows(0.6, 0.6, 0.1, 0.1, 0.1, 0.6, 0.6), 9.0), SpeakerVerdict.Kept)

  test("silence matches nobody's voice, so it neither sets aside nor cuts the user's speech"):
    val ws = windows(0.7, 0.7, 0.7) ++ Seq(
      SpeakerWindow(Span(3, 6), -70, 0.05),
      SpeakerWindow(Span(4, 7), -70, 0.05),
      SpeakerWindow(Span(5, 8), -70, 0.05)
    )
    assertEquals(verdict(ws, 8.0), SpeakerVerdict.Kept)

  test("another voice with only silence beside it is set aside"):
    val ws = windows(0.1, 0.1, 0.1) ++ Seq(SpeakerWindow(Span(3, 6), -70, 0.5), SpeakerWindow(Span(4, 7), -70, 0.5))
    assertEquals(verdict(ws, 7.0), SpeakerVerdict.SetAside)

  test("a recording no longer than one window is judged by that window"):
    assertEquals(verdict(Seq(SpeakerWindow(Span(0, 2.6), -25, 0.15)), 2.6), SpeakerVerdict.SetAside)
    assertEquals(verdict(Seq(SpeakerWindow(Span(0, 2.6), -25, 0.34)), 2.6), SpeakerVerdict.Kept)

  test("a recording with no windows to judge is kept"):
    assertEquals(verdict(Nil, 0.4), SpeakerVerdict.Kept)

  test("the stored codes read back"):
    SpeakerCheck.values.foreach(check => assertEquals(SpeakerCheck.fromCode(check.code), Some(check)))
    assertEquals(SpeakerCheck.fromCode(null), None)
