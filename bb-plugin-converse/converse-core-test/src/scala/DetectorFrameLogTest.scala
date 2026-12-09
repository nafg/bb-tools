package conversecore

class DetectorFrameLogTest extends munit.FunSuite:
  private def frame(at: Int) = JudgedFrame(speechProbability = 0.5, rms = 0.1, judgedAt = at.toDouble)

  test("a capture holds the pre-roll frames before it and every frame until it ends"):
    val log = DetectorFrameLog(preRollFrames = 3)
    (1 to 10).foreach(at => log.record(frame(at)))
    log.beginCapture()
    (11 to 20).foreach(at => log.record(frame(at)))
    assertEquals(log.endCapture().map(_.judgedAt.toInt), (8 to 20).toVector)

  test("a capture that begins right after another ends has the earlier one's last frames as its pre-roll"):
    val log = DetectorFrameLog(preRollFrames = 3)
    log.beginCapture()
    (1 to 10).foreach(at => log.record(frame(at)))
    val _ = log.endCapture()
    log.beginCapture()
    log.record(frame(11))
    assertEquals(log.endCapture().map(_.judgedAt.toInt), Vector(8, 9, 10, 11))

  test("an abandoned capture's frames are not kept beyond the pre-roll"):
    val log = DetectorFrameLog(preRollFrames = 3)
    log.beginCapture()
    (1 to 10).foreach(at => log.record(frame(at)))
    log.abandonCapture()
    log.beginCapture()
    assertEquals(log.endCapture().map(_.judgedAt.toInt), Vector(8, 9, 10))
