package mavencentral

import bbplugin.*
import mavencore.*
import subscriptionsource.{CheckRequest, CheckResult, Resolution}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js.annotation.JSExportTopLevel

given ExecutionContext = ExecutionContext.parasitic

private def check(request: CheckRequest): Future[CheckResult] =
  (MavenArtifact.parse(request.kind, request.subject), request.previous.map(MavenState.decode)) match
    case (Left(e), _)              => Future.failed(IllegalArgumentException(e))
    case (_, Some(Left(e)))        => Future.failed(IllegalStateException(e))
    case (Right(artifact), stored) =>
      val previous = stored.flatMap(_.toOption)
      val now = artifact.version match
        case Some(v) => MavenCentral.isAvailable(artifact.group, artifact.artifact, v).map(MavenState.Version(_))
        case None    => MavenCentral.versions(artifact.group, artifact.artifact).map(MavenState.Versions(_))
      now.map(MavenWatch.check(artifact, previous, _))

@JSExportTopLevel("default")
def plugin(bb: BbApi): Unit =
  subscriptionsourcerpc.SourceServer.register(
    bb,
    eventTypes = List(MavenTypes.root),
    resolve = request =>
      MavenArtifact.parse(request.kind, request.subject).fold(Resolution.Invalid(_), a => Resolution.Resolved(a.label, a.label)),
    check = check
  )
