package conversecore

/** The user's voice as one unit vector: the mean of speaker embeddings taken
  * from recordings of them, after leaving out the windows far from the rest,
  * which are other voices or noise that got into those recordings.
  */
object VoiceProfile:
  /** Fewer windows than this, after outliers are left out, describe a voice
    * too thinly to judge others by.
    */
  val FewestWindows = 30

  /** A window this far from the mean of the others is left out. The user's
    * windows matched their profile at 0.45 and above in the stored
    * recordings; other voices at 0.3 and below.
    */
  val OutlierBelow = 0.35

  def build(embeddings: Seq[Vector[Double]]): Either[String, Vector[Double]] =
    def tooFew(n: Int) = Left(s"$n windows of speech to learn the voice from; at least $FewestWindows are needed")
    if embeddings.size < FewestWindows then tooFew(embeddings.size)
    else
      // Twice: the first mean is pulled toward the outliers it then excludes.
      val first  = unit(mean(embeddings))
      val second = unit(mean(embeddings.filter(cosine(_, first) >= OutlierBelow)))
      val kept   = embeddings.filter(cosine(_, second) >= OutlierBelow)
      if kept.size < FewestWindows then tooFew(kept.size) else Right(unit(mean(kept)))

  def cosine(a: Vector[Double], b: Vector[Double]): Double =
    val norms = math.sqrt(dot(a, a)) * math.sqrt(dot(b, b))
    if norms == 0 then 0 else dot(a, b) / norms

  private def dot(a: Vector[Double], b: Vector[Double]): Double = a.lazyZip(b).map(_ * _).sum

  private def mean(vectors: Seq[Vector[Double]]): Vector[Double] =
    if vectors.isEmpty then Vector.empty
    else vectors.reduce((a, b) => a.lazyZip(b).map(_ + _)).map(_ / vectors.size)

  private def unit(v: Vector[Double]): Vector[Double] =
    val norm = math.sqrt(dot(v, v))
    if norm == 0 then v else v.map(_ / norm)
