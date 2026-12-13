package conversecore

class TimeStretchTest extends munit.FunSuite:
  private val Rate = 24000

  private def sine(hz: Double, seconds: Double): IArray[Float] =
    IArray.tabulate((Rate * seconds).toInt)(i => (0.5 * math.sin(2 * math.Pi * hz * i / Rate)).toFloat)

  /** The whole output for `input` fed in pieces of `piece` samples. */
  private def stretched(speed: Double, input: IArray[Float], piece: Int): IArray[Float] =
    val (last, out) = input.grouped(piece).foldLeft((TimeStretch(speed, Rate, 1), IArray.empty[Float])) {
      case ((stretch, soFar), chunk) =>
        val (next, produced) = stretch.feed(IArray(chunk))
        (next, soFar ++ produced(0))
    }
    out ++ last.finish(0)

  /** Frequency estimated from upward zero crossings, away from the ends. */
  private def frequency(samples: IArray[Float]): Double =
    val middle    = samples.slice(Rate / 10, samples.length - Rate / 10)
    val crossings = middle.indices.drop(1).count(i => middle(i - 1) < 0 && middle(i) >= 0)
    crossings.toDouble * Rate / middle.length

  private def rms(samples: IArray[Float]): Double =
    val middle = samples.slice(Rate / 10, samples.length - Rate / 10)
    math.sqrt(middle.map(s => s.toDouble * s).sum / middle.length)

  test("at natural speed the audio passes through unchanged"):
    val input = sine(220, 0.5)
    assertEquals(stretched(1.0, input, 1000).toSeq, input.toSeq)

  test("the output is as long as the speed makes the input"):
    val input = sine(220, 2.0)
    for speed <- List(0.8, 1.25, 1.5, 2.0) do
      assertEquals(stretched(speed, input, 4096).length, math.round(input.length / speed).toInt, s"speed $speed")

  test("faster or slower, the pitch stays the same"):
    val input = sine(220, 2.0)
    for speed <- List(0.8, 1.25, 1.5) do
      assertEqualsDouble(frequency(stretched(speed, input, 4096)), 220.0, 3.0, s"speed $speed")

  test("a steady tone keeps its loudness"):
    val input = sine(220, 2.0)
    for speed <- List(0.8, 1.25, 1.5) do
      assertEqualsDouble(rms(stretched(speed, input, 4096)), rms(input), 0.03, s"speed $speed")

  test("how the input is divided into pieces does not change the output"):
    val input = IArray.tabulate(Rate)(i => (0.4 * math.sin(i * 0.05) + 0.3 * math.sin(i * 0.011 + 1)).toFloat)
    val whole = stretched(1.3, input, input.length)
    for piece <- List(1, 97, 1024) do assertEquals(stretched(1.3, input, piece).toSeq, whole.toSeq, s"pieces of $piece")

  test("every channel is cut at the same places"):
    val left  = sine(220, 1.0)
    val right = left.map(_ * 0.5f)
    val (stretch, out) = TimeStretch(1.4, Rate, 2).feed(IArray(left, right))
    val all = IArray.tabulate(2)(c => out(c) ++ stretch.finish(c))
    assertEquals(all(1).toSeq, all(0).map(_ * 0.5f).toSeq)
