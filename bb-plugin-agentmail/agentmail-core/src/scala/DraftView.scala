package agentmailcore

final case class DraftAttachment(filename: String, attachmentId: String)

/** A pending draft as it is now, as an agent reads it. `text` is its Markdown body and `html` the HTML version. */
final case class DraftView(
    draftId: String,
    to: List[String],
    cc: List[String],
    bcc: List[String],
    subject: String,
    text: String,
    html: String,
    attachments: List[DraftAttachment],
    inReplyTo: String
):
  /** Changes whenever the recipients, subject, either version of the body or the attachments change. */
  lazy val hash: String =
    def list(values: List[String]) = values.size.toString :: values
    DraftView.fnv1a64(
      list(to) ++ list(cc) ++ list(bcc) ++ List(subject, text, html) ++
        list(attachments.flatMap(a => List(a.filename, a.attachmentId)))
    )

  /** The draft's recipients, subject, attachments and body, with its hash. */
  def describe: String =
    val headers = List(
      Some(s"Draft $draftId, pending the user's review. NOT SENT."),
      Some(s"Hash: $hash"),
      Option.when(inReplyTo.nonEmpty)(s"In reply to message: $inReplyTo"),
      Some(s"To: ${to.mkString(", ")}"),
      Option.when(cc.nonEmpty)(s"Cc: ${cc.mkString(", ")}"),
      Option.when(bcc.nonEmpty)(s"Bcc: ${bcc.mkString(", ")}"),
      Some(s"Subject: $subject"),
      Option.when(attachments.nonEmpty)(s"Attachments: ${attachments.map(_.filename).mkString(", ")}")
    ).flatten
    (headers :+ "" :+ "Body:" :+ text).mkString("\n")

object DraftView:
  /** Why an update made against `expectedHash` was refused, with the draft as it is now. */
  def changedReport(expectedHash: String, current: DraftView): String =
    s"""Draft ${current.draftId} was NOT updated: it no longer matches hash $expectedHash. It changed since you last saw it, most likely because the user edited it in the Email panel. Here it is now. Redo your change on top of this version, keeping the user's edits, and pass its hash ${current.hash}.
       |
       |${current.describe}""".stripMargin

  /** 64-bit FNV-1a over the fields, each prefixed with its length so that no two lists of fields run together into
    * the same input. Spots changes; not meant to resist tampering.
    */
  private def fnv1a64(fields: List[String]): String =
    val input = fields.map(f => s"${f.length}:$f").mkString
    var h     = 0xcbf29ce484222325L
    input.foreach { c =>
      h = (h ^ (c & 0xff)) * 0x100000001b3L
      h = (h ^ (c >>> 8)) * 0x100000001b3L
    }
    val hex = java.lang.Long.toHexString(h)
    "0" * (16 - hex.length) + hex
