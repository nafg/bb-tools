package conversecore

class SpeechSpeedTest extends munit.FunSuite:
  test("a speed asked for outright is taken, within the range"):
    assertEquals(SpeechSpeed.requested(1.0, speed = Some(1.3), by = None), Some(1.3))
    assertEquals(SpeechSpeed.requested(1.0, speed = Some(5.0), by = None), Some(SpeechSpeed.Max))
    assertEquals(SpeechSpeed.requested(1.0, speed = Some(0.1), by = None), Some(SpeechSpeed.Min))

  test("a change is made from the current speed, rounded to hundredths"):
    assertEquals(SpeechSpeed.requested(1.2, speed = None, by = Some(0.1)), Some(1.3))
    assertEquals(SpeechSpeed.requested(1.2, speed = None, by = Some(-0.15)), Some(1.05))
    assertEquals(SpeechSpeed.requested(1.9, speed = None, by = Some(0.5)), Some(SpeechSpeed.Max))

  test("asking for neither, both, or no number asks for nothing"):
    assertEquals(SpeechSpeed.requested(1.0, None, None), None)
    assertEquals(SpeechSpeed.requested(1.0, Some(1.2), Some(0.1)), None)
    assertEquals(SpeechSpeed.requested(1.0, Some(Double.NaN), None), None)
