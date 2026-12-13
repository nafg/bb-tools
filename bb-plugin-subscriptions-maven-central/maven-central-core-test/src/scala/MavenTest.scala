package mavencore

import subscriptionsource.{AttributeValue, Catalog, Event}

class MavenTest extends munit.FunSuite:
  test("reads Maven Central artifacts and versions from coordinates and URLs"):
    val versioned = Right(MavenArtifact("io.github.nafg", "slick-additions_3", Some("0.18.0")))
    val any       = Right(MavenArtifact("io.github.nafg", "slick-additions_3", None))
    assertEquals(MavenArtifact.parse(MavenTypes.version, "io.github.nafg:slick-additions_3:0.18.0"), versioned)
    assertEquals(MavenArtifact.parse(MavenTypes.artifact, "io.github.nafg:slick-additions_3"), any)
    assertEquals(MavenArtifact.parse(MavenTypes.version, "https://central.sonatype.com/artifact/io.github.nafg/slick-additions_3/0.18.0"), versioned)
    assertEquals(MavenArtifact.parse(MavenTypes.artifact, "https://mvnrepository.com/artifact/io.github.nafg/slick-additions_3"), any)
    assertEquals(MavenArtifact.parse(MavenTypes.version, "https://repo1.maven.org/maven2/io/github/nafg/slick-additions_3/0.18.0/"), versioned)
    assertEquals(MavenArtifact.parse(MavenTypes.artifact, "https://repo1.maven.org/maven2/io/github/nafg/slick-additions_3/"), any)
    val t = MavenArtifact("org.scala-lang", "scala3-library_3", Some("3.9.0"))
    assertEquals(MavenArtifact.parse(MavenTypes.version, t.label), Right(t))
    assertEquals(MavenArtifact.parse(MavenTypes.version, t.url), Right(t))
    assertEquals(t.label, "org.scala-lang:scala3-library_3:3.9.0")

  test("a version is not an artifact, an artifact is not a version, and something else is neither"):
    assertEquals(
      MavenArtifact.parse(MavenTypes.artifact, "g:a:1.0"),
      Left(
        "g:a:1.0 names version 1.0; a maven_central.artifact is group:artifact, or its page on central.sonatype.com, " +
          "mvnrepository.com or repo1.maven.org, and one version is a maven_central.version"
      )
    )
    assert(MavenArtifact.parse(MavenTypes.version, "g:a").left.exists(_.startsWith("can't read g:a as a maven_central.version")))
    assert(MavenArtifact.parse(MavenTypes.artifact, "https://github.com/slick/slick/pull/1").isLeft)

  test("a watched version is reported once when it appears, which ends the subscription"):
    val a = MavenArtifact("g", "a", Some("1.0"))
    assertEquals(MavenWatch.check(a, None, MavenState.Version(false)).events, Nil)
    val appeared = MavenWatch.check(a, Some(MavenState.Version(false)), MavenState.Version(true))
    assertEquals(appeared.events, List(Event(MavenTypes.resolvable, "g:a:1.0 is now on Maven Central and can be resolved.")))
    assert(appeared.finished)
    assertEquals(MavenWatch.check(a, Some(MavenState.Version(false)), MavenState.Version(false)).events, Nil)

  test("each new version of an artifact is reported"):
    val a = MavenArtifact("g", "a", None)
    assertEquals(
      MavenWatch.check(a, Some(MavenState.Versions(List("1.0"))), MavenState.Versions(List("1.0", "1.1", "1.2"))).events,
      List("1.1", "1.2").map(v => Event(MavenTypes.published, s"New version of g:a on Maven Central: $v.", Map("version" -> AttributeValue.One(v))))
    )

  test("stored states round-trip"):
    List(MavenState.Version(true), MavenState.Version(false), MavenState.Versions(List("1.0", "1.1")))
      .foreach(st => assertEquals(MavenState.decode(st.encode), Right(st)))

  test("the event types nest by name, and every event is of one of them"):
    assertEquals(MavenTypes.root.misnamed, Nil)
    val catalog = Catalog(List(MavenTypes.root))
    assertEquals(catalog.kindOf(MavenTypes.published).map(_.name), Some(MavenTypes.artifact))
    assertEquals(catalog.kindOf(MavenTypes.resolvable).map(_.name), Some(MavenTypes.version))
