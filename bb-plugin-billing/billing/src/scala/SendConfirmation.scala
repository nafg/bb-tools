package billing

import bbplugin.BbApi
import bbplugin.Dyn.str
import billingcore.*

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** Sending a thread from an agent: the plan is shown to the user in the thread's composer and nothing is written to
  * Zoho until they confirm it. What goes out is exactly the time and notes shown; when some of that time can no longer
  * be billed, it is refused.
  */
object SendConfirmation:
  val RendererId = "send-thread"

  /** Resolves to what happened, or why nothing or not everything was sent. */
  def run(
    bb: BbApi,
    commands: Commands,
    threadId: String,
    root: String,
    pick: DraftPick,
    subthreads: Boolean,
    signal: js.Any
  )(using ExecutionContext): Future[Either[String, String]] =
    val asked =
      for
        _       <- commands.run(BillingRpc.Summarize(root, subthreads, pick))
        plan    <- commands.run(BillingRpc.Draft(root, subthreads, pick))
        outcome <- plan.toSend match
                     case Left(problems)   => Future.successful(Left(s"Cannot send yet: ${problems.mkString("; ")}"))
                     case Right(confirmed) =>
                       ask(bb, threadId, plan, signal).flatMap {
                         case Some(whyNot) => Future.successful(Left(whyNot))
                         case None         => commands.run(BillingRpc.SubmitEntries(root, confirmed)).map(told(plan, _, _))
                       }
      yield outcome
    asked.recover { case e => Left(errorMessage(e)) }

  /** Shows the user the plan and waits: None when they confirm it, else why nothing is to be sent. */
  private def ask(bb: BbApi, threadId: String, plan: PlanResult, signal: js.Any)(using ExecutionContext): Future[Option[String]] =
    val request = js.Dynamic.literal(
      "threadId"     -> threadId,
      "rendererId"   -> RendererId,
      "title"        -> s"Send ${plan.root.title} to Zoho Books",
      "payload"      -> Json.sendConfirmation(plan),
      "presentation" -> js.Dynamic.literal(
        "label" -> js.Dynamic.literal(
          "pending"   -> "Waiting for you to confirm sending time to Zoho Books",
          "completed" -> "Answered about sending time to Zoho Books"
        )
      )
    )
    val options = js.Dynamic.literal()
    if signal != null && !js.isUndefined(signal) then options.updateDynamic("signal")(signal)
    bb.ui.requestInput(request, options).toFuture.map { answer =>
      str(answer.outcome) match
        case "submitted" =>
          Option.unless(answer.value.asInstanceOf[js.Dynamic].confirm.asInstanceOf[js.UndefOr[Boolean]].getOrElse(false))(
            "The user declined to send. Nothing was sent."
          )
        case other       =>
          Some(s"The user did not confirm (${Option(str(answer.reason)).filter(_.nonEmpty).getOrElse(other)}). Nothing was sent.")
    }

  private def told(plan: PlanResult, sent: Vector[SubmissionRecord], failure: Option[String]): Either[String, String] =
    val entries = sent.flatMap(_.entries).map(e =>
      s"${e.day} ${ZohoEntries.logTime(e.minutes)}" +
        e.timeEntryId.fold(" (no entry: earlier sends that day already bill it)")(id => s" (entry $id)")
    )
    val said    = s"Sent ${plan.root.title} to Zoho Books: ${entries.mkString(", ")}"
    failure match
      case None                       => Right(said)
      case Some(why) if sent.isEmpty  => Left(s"Nothing was sent. $why")
      case Some(why)                  => Left(s"$said. Then it stopped: $why")
