package reviewbuild

import com.typesafe.config.*
import reviewcore.*

import scala.jdk.CollectionConverters.*

/** Reads a project's settings from HOCON on standard input. Prints them, or what is wrong with them, as JSON. */
@main def settings(): Unit =
  println(upickle.default.write(SettingsFile.read(String(System.in.readAllBytes(), "UTF-8"))))

object SettingsFile:
  private final class Wrong(message: String) extends Exception(message)

  private def wrong(at: ConfigOrigin, message: String) = throw Wrong(s"${at.description}: $message")

  /** The settings, or what is wrong with them and in which line. What the text includes by `classpath` is found where this program's classes are. */
  def read(text: String): Either[String, ProjectSettings] =
    try
      val options = ConfigParseOptions.defaults.setOriginDescription(ProjectSettings.FileName).setClassLoader(getClass.getClassLoader)
      val config  = ConfigFactory.parseString(text, options).resolve()
      onlyHas(config, "releaseNotes", "models", "questions")
      val questions = config.getConfig("questions")
      // HOCON doesn't keep the order in which the questions are written, and it has to be the same each time.
      val asked = questions.root.keySet.asScala.toVector.sorted.flatMap(name => question(name, questions))
      Right(ProjectSettings(oneOf(config, "releaseNotes", ReleaseNotes.values.toVector)(_.name), asked))
    catch case e: (ConfigException | Wrong) => Left(e.getMessage)

  /** The question with that name, unless it is turned off. */
  private def question(name: String, questions: Config): Option[Question] =
    val at = questions.root.get(name)
    if !name.matches("[a-z0-9]+(-[a-z0-9]+)*") then wrong(at.origin, s"\"$name\" has to be words in lower case with hyphens between them")
    val settings = questions.getConfig(ConfigUtil.quoteString(name))
    onlyHas(settings, "about", "title", "models", "ask", "enabled", "dependsOnWholeCommit")
    val missing = List("about", "title", "models", "ask").filterNot(settings.hasPath)
    if missing.nonEmpty then
      val others = questions.root.asScala.collect { case (other, value: ConfigObject) if value.containsKey("ask") => other }.toVector.sorted
      wrong(at.origin, s"the question $name has no ${missing.mkString(", ")}. If it isn't a new one, its name has to be one of ${others.mkString(", ")}")
    Option.when(!settings.hasPath("enabled") || settings.getBoolean("enabled"))(
      Question(name, oneOf(settings, "about", Subject.values.toVector)(_.name), settings.getString("title"), models(settings), settings.getString("ask").stripTrailing.stripIndent.trim,
        settings.hasPath("dependsOnWholeCommit") && settings.getBoolean("dependsOnWholeCommit"))
    )

  private def models(question: Config): Vector[Model] =
    question.getConfigList("models").asScala.toVector.map { model =>
      onlyHas(model, "model", "effort")
      Model(model.getString("model"), model.getString("effort"))
    }

  private def onlyHas(config: Config, known: String*): Unit =
    config.root.asScala.find((key, _) => !known.contains(key)).foreach((key, value) => wrong(value.origin, s"there is no setting \"$key\" here, only ${known.mkString(", ")}"))

  private def oneOf[A](config: Config, path: String, values: Vector[A])(nameOf: A => String): A =
    val name = config.getString(path)
    values.find(nameOf(_) == name).getOrElse(wrong(config.getValue(path).origin, s"$path is \"$name\", but has to be one of ${values.map(nameOf).mkString(", ")}"))
