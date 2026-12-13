package mavencore

import subscriptionsource.*

/** The event types of Maven Central, with its kinds of subject: an artifact, and one version of an artifact. */
object MavenTypes:
  val artifact   = "maven_central.artifact"
  val published  = "maven_central.artifact.published"
  val version    = "maven_central.version"
  val resolvable = "maven_central.version.resolvable"

  private val pages = "or its page on central.sonatype.com, mvnrepository.com or repo1.maven.org"

  /** How a subject of `kind` is written. */
  def written(kind: String): String =
    if kind == artifact then s"group:artifact, $pages"
    else if kind == version then s"group:artifact:version, $pages"
    else s"$artifact or $version, not $kind"

  val root: EventType = EventType(
    "maven_central",
    "Maven Central, read from its repository directly rather than its search site, which lags behind",
    children = List(
      EventType(
        artifact,
        "a new version of it is published",
        subject = Some(SubjectKind(written(artifact))),
        children = List(
          EventType(published, "Maven Central lists a new version of it", attributes = List(Attribute("version", "the new version")))
        )
      ),
      EventType(
        version,
        "it can be resolved",
        subject = Some(SubjectKind(written(version), endsWhen = Some("it can be resolved"))),
        children = List(EventType(resolvable, "a build can resolve it from Maven Central"))
      )
    )
  )

/** A Maven Central artifact, or with `version` one version of it. */
final case class MavenArtifact(group: String, artifact: String, version: Option[String]):
  def url: String   = s"https://central.sonatype.com/artifact/$group/$artifact" + version.fold("")("/" + _)
  def label: String = s"$group:$artifact" + version.fold("")(":" + _)

object MavenArtifact:
  private val Coordinates = """^([A-Za-z0-9_.-]+):([A-Za-z0-9_.-]+)(?::([A-Za-z0-9_.+-]+))?$""".r
  private val Url         = """^https?://([^/?#]+)(/[^?#]*)?(?:[?#].*)?$""".r
  private val Segment     = """[A-Za-z0-9_.+-]+"""
  /** central.sonatype.com and mvnrepository.com share this path shape. */
  private val ArtifactPage = s"""^/artifact/($Segment)/($Segment)(?:/($Segment))?$$""".r
  private val RepoPath     = s"""^/maven2/(.+)/($Segment)(?:/($Segment))?$$""".r

  private def of(group: String, artifact: String, version: String | Null) =
    MavenArtifact(group, artifact, Option(version).map(_.nn))

  /** A repo1.maven.org path ends either with the artifact or with artifact/version. A version directory always
    * starts with a digit; an artifact name does not have to, so a trailing segment starting with a digit is taken as
    * the version.
    */
  private def fromRepoPath(groupPath: String, last2: String, last: String | Null): MavenArtifact =
    Option(last).map(_.nn) match
      case Some(v) => MavenArtifact(groupPath.replace('/', '.'), last2, Some(v))
      case None =>
        val parts = groupPath.split('/').toList
        if last2.headOption.exists(_.isDigit) && parts.size >= 2 then
          MavenArtifact(parts.init.mkString("."), parts.last, Some(last2))
        else MavenArtifact(groupPath.replace('/', '.'), last2, None)

  /** The artifact or version `input` names, in any form [[MavenTypes.written]] gives. */
  private def read(input: String): Option[MavenArtifact] = input.trim match
    case Coordinates(g, a, v) => Some(of(g, a, v))
    case Url(host, rawPath) if host == "central.sonatype.com" || host == "mvnrepository.com" =>
      Option(rawPath).getOrElse("").stripSuffix("/") match
        case ArtifactPage(g, a, v) => Some(of(g, a, v))
        case _                     => None
    case Url(host, rawPath) if host == "repo1.maven.org" || host == "repo.maven.apache.org" =>
      Option(rawPath).getOrElse("").stripSuffix("/") match
        case RepoPath(groupPath, a, v) => Some(fromRepoPath(groupPath, a, v))
        case _                         => None
    case _ => None

  /** Reads `input` as a subject of `kind`: an artifact for [[MavenTypes.artifact]], a version for
    * [[MavenTypes.version]].
    */
  def parse(kind: String, input: String): Either[String, MavenArtifact] =
    read(input) match
      case Some(a @ MavenArtifact(_, _, None)) if kind == MavenTypes.artifact   => Right(a)
      case Some(a @ MavenArtifact(_, _, Some(_))) if kind == MavenTypes.version => Right(a)
      case Some(MavenArtifact(_, _, Some(v))) if kind == MavenTypes.artifact =>
        Left(s"$input names version $v; a ${MavenTypes.artifact} is ${MavenTypes.written(kind)}, and one version is a ${MavenTypes.version}")
      case _ => Left(s"can't read $input as a $kind: write ${MavenTypes.written(kind)}")

/** What the plugin remembers of an artifact between checks. Stored as one line. */
enum MavenState:
  /** Whether one version can be resolved yet. */
  case Version(available: Boolean)
  /** Every version Maven Central lists for an artifact. */
  case Versions(versions: List[String])

  def encode: String = this match
    case Version(available) => s"maven-version ${if available then "available" else "pending"}"
    case Versions(versions) => ("maven-versions" :: versions).mkString(" ")

object MavenState:
  def decode(s: String): Either[String, MavenState] = s.split(' ').toList match
    case "maven-version" :: "available" :: Nil => Right(Version(true))
    case "maven-version" :: "pending" :: Nil   => Right(Version(false))
    case "maven-versions" :: versions          => Right(Versions(versions))
    case _                                     => Left(s"unreadable stored state: $s")

object MavenWatch:
  def describe(s: MavenState): String = s match
    case MavenState.Version(available) => if available then "available on Maven Central" else "not on Maven Central yet"
    case MavenState.Versions(versions) =>
      if versions.isEmpty then "no versions on Maven Central"
      else s"latest versions ${versions.takeRight(3).reverse.mkString(", ")}"

  /** What happened to `artifact` since `previous`, and what to remember. A first check (`previous` empty) reports
    * nothing.
    */
  def check(artifact: MavenArtifact, previous: Option[MavenState], now: MavenState): CheckResult =
    val events = (previous, now) match
      case (Some(MavenState.Version(false)), MavenState.Version(true)) =>
        List(Event(MavenTypes.resolvable, s"${artifact.label} is now on Maven Central and can be resolved."))
      case (Some(MavenState.Versions(before)), MavenState.Versions(after)) =>
        after.filterNot(before.toSet).map { v =>
          Event(MavenTypes.published, s"New version of ${artifact.label} on Maven Central: $v.", Map("version" -> AttributeValue.One(v)))
        }
      case _ => Nil
    CheckResult(
      state = now.encode,
      label = artifact.label,
      summary = describe(now),
      link = artifact.url,
      events = events,
      finished = now == MavenState.Version(true)
    )
