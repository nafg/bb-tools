package conversecore

class VoiceProfileTest extends munit.FunSuite:
  private val user  = Vector(1.0, 0.0, 0.0)
  private val other = Vector(0.0, 1.0, 0.0)

  /** `base` turned a little toward the third axis, differently each time. */
  private def near(base: Vector[Double], i: Int): Vector[Double] = base.updated(2, 0.1 * (i % 5))

  test("the profile is the user's voice even when other voices got into their recordings"):
    val embeddings = (0 until 40).map(near(user, _)) ++ (0 until 12).map(near(other, _))
    val profile    = VoiceProfile.build(embeddings).toOption.get
    assert(VoiceProfile.cosine(profile.vector, user) > 0.97, profile)
    assert(VoiceProfile.cosine(profile.vector, other) < 0.05, profile)
    assertEquals(profile.windows, 40)

  test("too few windows make no profile"):
    assert(VoiceProfile.build((0 until 10).map(near(user, _))).isLeft)

