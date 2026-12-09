package conversecore

class ModelStateResetsTest extends munit.FunSuite:
  private val Quiet  = 0.1
  private val Speech = 0.9

  private def resetsOver(resets: ModelStateResets, scores: Seq[Double]): Seq[Int] =
    scores.zipWithIndex.collect { case (score, index) if resets.frameJudged(score) => index }

  test("with no candidate open, the state is reset once every interval"):
    val resets = ModelStateResets(intervalFrames = 4, positiveSpeechThreshold = 0.3)
    assertEquals(resetsOver(resets, Seq.fill(12)(Quiet)), Seq(3, 7, 11))

  test("an open candidate is never reset, and the frame after it closes is"):
    val resets = ModelStateResets(intervalFrames = 4, positiveSpeechThreshold = 0.3)
    resets.candidateOpened()
    assertEquals(resetsOver(resets, Seq.fill(10)(Quiet)), Nil)
    resets.candidateClosed()
    assertEquals(resetsOver(resets, Seq.fill(5)(Quiet)), Seq(0, 4))

  test("a frame scored as speech, which is about to open a candidate, does not reset the state"):
    val resets = ModelStateResets(intervalFrames = 4, positiveSpeechThreshold = 0.3)
    assertEquals(resetsOver(resets, Seq(Quiet, Quiet, Quiet, Speech)), Nil)
