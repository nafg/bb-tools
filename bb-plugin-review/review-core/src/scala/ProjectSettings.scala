package reviewcore

import upickle.default.ReadWriter

final case class ProjectSettings(questions: Vector[Question]) derives ReadWriter

object ProjectSettings:
  /** Has a project's own settings, in the top folder of its repository. */
  val FileName = "bb-review.conf"

  /** Has what a project starts from when it includes it by this name. It is in the plugin's folder. */
  val DefaultsFileName = "review-defaults.conf"

  /** The text that a project without a file is taken to have. */
  val DefaultText = s"""include required(classpath("$DefaultsFileName"))"""
