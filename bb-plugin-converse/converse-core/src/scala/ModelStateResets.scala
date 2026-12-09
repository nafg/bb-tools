package conversecore

/** When to reset the speech model's recurrent state. Left to run for the
  * whole of a long session, the state came to score speech lower than the
  * same model starting fresh on the same audio, low enough to cut an
  * utterance at words it no longer took for speech. So it is reset after a
  * speech candidate closes and then every `intervalFrames` frames until the
  * next one opens: speech is judged from a state begun at most that long
  * before it, and never reset partway through.
  *
  * A frame scored as speech opens a candidate only after it is judged, so it
  * never resets the state: that would reset it at the start of speech.
  */
final class ModelStateResets(intervalFrames: Int, positiveSpeechThreshold: Double):
  private var candidateOpen = false
  private var idleFrames    = 0

  def candidateOpened(): Unit = candidateOpen = true

  def candidateClosed(): Unit =
    candidateOpen = false
    idleFrames = intervalFrames

  /** Whether to reset the state now, before the next frame is judged. */
  def frameJudged(speechProbability: Double): Boolean =
    if candidateOpen || speechProbability >= positiveSpeechThreshold then false
    else
      idleFrames += 1
      val due = idleFrames >= intervalFrames
      if due then idleFrames = 0
      due
