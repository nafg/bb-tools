package reviewcore

import upickle.default.ReadWriter

/** Where a project's commits say what users of the software will notice. */
enum ReleaseNotes(val name: String) derives ReadWriter:
  /** The project keeps no release notes. */
  case Nowhere extends ReleaseNotes("none")
  case Paragraph extends ReleaseNotes("paragraph")

  /** Among the last lines of the message, in a form of the project's own. */
  case Trailers extends ReleaseNotes("trailers")

  /** What an author has to know of this before explaining a commit. */
  def instruction: Option[String] = this match
    case Nowhere   => None
    case Paragraph => Some("This project's commit messages say what users of the software will notice: give releaseNotes, \"none\" if they notice nothing.")
    case Trailers  => Some("This project has its release notes in trailers: give them in trailers, in the form its other commits have.")

  /** What is wrong with the `releaseNotes` that an author gave. */
  def problemWith(text: String): Option[String] = this match
    case Paragraph => Option.when(text.isBlank)("releaseNotes is missing: say what users of the software will notice, or \"none\"")
    case Nowhere   => Option.when(ExplanationInput.isGiven(text))("this project keeps no release notes: leave releaseNotes out")
    case Trailers  => Option.when(ExplanationInput.isGiven(text))("this project has its release notes in trailers: give them there, and leave releaseNotes out")

final case class ProjectSettings(releaseNotes: ReleaseNotes, questions: Vector[Question]) derives ReadWriter

object ProjectSettings:
  /** Has a project's own settings, in the top folder of its repository. */
  val FileName = "bb-review.conf"

  /** Has what a project starts from when it includes it by this name. It is in the plugin's folder. */
  val DefaultsFileName = "review-defaults.conf"

  /** The text that a project without a file is taken to have. */
  val DefaultText = s"""include required(classpath("$DefaultsFileName"))"""
