package conversecore

class ShownSentenceTest extends munit.FunSuite:
  private def shown(page: String, sentence: String, from: Int = 0): Option[String] =
    ShownSentence.find(page, sentence, from).map((start, end) => page.substring(start, end))

  test("finds a sentence the page renders with other spacing and punctuation"):
    val page = "Intro line.\nIt’s “done” — mostly.Next sentence follows."
    assertEquals(shown(page, "It's \"done\" - mostly."), Some("It’s “done” — mostly"))

  test("a sentence that appears twice is found after the place given, else from the start"):
    val page = "Yes. Then more. Yes. The end."
    assertEquals(ShownSentence.find(page, "Yes.", from = 5), Some((16, 19)))
    assertEquals(ShownSentence.find(page, "Yes.", from = 25), Some((0, 3)))

  test("a sentence the page does not show, or one with no letters, is not found"):
    assertEquals(shown("Something else entirely.", "Not here."), None)
    assertEquals(shown("Anything.", "..."), None)

  test("text split across what were separate elements on the page still matches"):
    assertEquals(shown("Run smsChat's tests now", "Run smsChat's tests now."), Some("Run smsChat's tests now"))
