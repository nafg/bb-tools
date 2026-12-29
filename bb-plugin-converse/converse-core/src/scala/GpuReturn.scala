package conversecore

/** When a local speech server that fell back to the CPU, for want of GPU
  * memory when it started, is started afresh so it loads on the GPU: once it
  * reports that the GPU has room for it again, and it has gone unused for
  * [[QuietMs]], so the restart (the model loading again) falls between
  * replies rather than in one. A server never used (`lastUseAt` 0) is left
  * alone.
  */
object GpuReturn:
  val QuietMs = 60_000.0

  def due(device: String, gpuFits: Boolean, lastUseAt: Double, now: Double): Boolean =
    device == "cpu" && gpuFits && lastUseAt > 0 && now - lastUseAt >= QuietMs
