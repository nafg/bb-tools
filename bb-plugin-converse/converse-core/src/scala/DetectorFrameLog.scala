package conversecore

import scala.collection.mutable

/** One frame as the speech detector judged it: its speech probability, its
  * loudness (RMS), and when it was judged (epoch milliseconds).
  */
final case class JudgedFrame(speechProbability: Double, rms: Double, judgedAt: Double)

/** The frames the speech detector judged for one capture: the last
  * `preRollFrames` before it began, which judged the audio a recording keeps
  * from before speech was detected, and every frame from then until it ends.
  * Between captures only the latest `preRollFrames` are kept.
  */
final class DetectorFrameLog(preRollFrames: Int):
  private val frames    = mutable.ArrayBuffer.empty[JudgedFrame]
  private var capturing = false

  def record(frame: JudgedFrame): Unit =
    frames += frame
    if !capturing then keepPreRollOnly()

  def beginCapture(): Unit = capturing = true

  /** The capture's frames. The latest of them stay as the next capture's
    * pre-roll, since it can begin at once.
    */
  def endCapture(): Vector[JudgedFrame] =
    val captured = frames.toVector
    abandonCapture()
    captured

  def abandonCapture(): Unit =
    capturing = false
    keepPreRollOnly()

  private def keepPreRollOnly(): Unit =
    if frames.length > preRollFrames then frames.remove(0, frames.length - preRollFrames)
