package forgecore

import subscriptionsource.*

import scala.util.matching.Regex

enum Forge:
  case GitHub, GitLab

  def types: ForgeTypes = this match
    case GitHub => ForgeTypes.gitHub
    case GitLab => ForgeTypes.gitLab

  /** The prefix GitLab puts before repository pages such as `tree` and `tags`; GitHub has none. */
  def pagePrefix: String = this match
    case GitHub => ""
    case GitLab => "/-"

/** A repository on a forge. `project` is its path: `owner/repo` on GitHub, `group/subgroup/project` on GitLab. */
final case class Repo(forge: Forge, host: String, project: String):
  def url: String = s"https://$host/$project"

/** A GitHub pull request or a GitLab merge request. */
final case class ChangeRequest(repo: Repo, number: Int):
  def url: String = repo.forge match
    case Forge.GitHub => s"${repo.url}/pull/$number"
    case Forge.GitLab => s"${repo.url}/-/merge_requests/$number"

  /** How a person would refer to it, e.g. `owner/repo#12` or `group/project!34`. */
  def label: String = repo.forge match
    case Forge.GitHub => s"${repo.project}#$number"
    case Forge.GitLab => s"${repo.project}!$number"

/** Something on GitHub or GitLab that a thread can subscribe to, identified by its URL. */
enum ForgeSubject:
  case Change(changeRequest: ChangeRequest)
  /** A branch, as far as its latest commit. */
  case Branch(repo: Repo, name: String)
  case Repository(repo: Repo)

  def forge: Forge = this match
    case Change(cr)    => cr.repo.forge
    case Branch(r, _)  => r.forge
    case Repository(r) => r.forge

  def url: String = this match
    case Change(cr)         => cr.url
    case Branch(repo, name) => s"${repo.url}${repo.forge.pagePrefix}/tree/$name"
    case Repository(repo)   => repo.url

  def label: String = this match
    case Change(cr)         => cr.label
    case Branch(repo, name) => s"$name on ${repo.project}"
    case Repository(repo)   => repo.project

object ForgeSubject:
  private val Url = """^https?://([^/?#]+)(/[^?#]*)?(?:[?#].*)?$""".r

  /** The path shapes of one forge's subjects. Each captures the project path, then the number or branch name. */
  private final case class Shapes(change: Regex, branch: Regex, repository: Regex)

  private val shapes = Map(
    Forge.GitHub -> Shapes(
      """^/([^/]+/[^/]+)/pull/(\d+)$""".r,
      """^/([^/]+/[^/]+)/(?:tree|commits)/(.+)$""".r,
      """^/([^/]+/[^/]+)(?:/.*)?$""".r
    ),
    Forge.GitLab -> Shapes(
      """^/(.+?)/-/merge_requests/(\d+)$""".r,
      """^/(.+?)/-/(?:tree|commits)/(.+)$""".r,
      """^/(.+?)(?:/-/.*)?$""".r
    )
  )

  /** Reads `input` as a subject of `kind`, one of `forge`'s kinds of subject, on any host. A pull or merge request's
    * URL may go on to a tab such as `/files` or `/diffs`, a branch's may be its commits page, and a repository's may be
    * any page in it; query strings and fragments are ignored.
    */
  def parse(forge: Forge, kind: String, input: String): Either[String, ForgeSubject] =
    val types      = forge.types
    val unreadable = s"can't read $input as a $kind: write ${types.written(kind)}"
    input.trim match
      case Url(host, rawPath) =>
        val path       = Option(rawPath).getOrElse("").stripSuffix("/")
        val withoutTab = path.replaceFirst("""/(files|commits|checks|changes|diffs|pipelines)$""", "")
        val shape      = shapes(forge)
        def repo(project: String) = Repo(forge, host, project)
        val subject =
          if kind == types.change then
            shape.change.unapplySeq(withoutTab).collect { case List(p, n) => Change(ChangeRequest(repo(p), n.toInt)) }
          else if kind == types.branch then shape.branch.unapplySeq(path).collect { case List(p, b) => Branch(repo(p), b) }
          else if kind == types.repository then shape.repository.unapplySeq(path).collect { case List(p) => Repository(repo(p)) }
          else None
        subject.toRight(unreadable)
      case _ => Left(unreadable)

/** One forge's event types, named under `github` or `gitlab`, with its kinds of subject: a pull or merge request, a
  * branch and a repository.
  */
final class ForgeTypes private (forge: Forge):
  private val (root, changeNoun, example, cli) = forge match
    case Forge.GitHub => ("github", "pull request", "https://github.com/owner/repo", "gh")
    case Forge.GitLab => ("gitlab", "merge request", "https://gitlab.com/group/project", "glab")

  val change   = s"$root.${changeNoun.replace(' ', '_')}"
  val merged   = s"$change.merged"
  val closed   = s"$change.closed"
  val reopened = s"$change.reopened"
  val pushed   = s"$change.pushed"

  val ci                 = s"$change.ci"
  val ciPassed           = s"$ci.passed"
  val ciFailed           = s"$ci.failed"
  val ciCanceled         = s"$ci.canceled"
  val ciAwaitingApproval = s"$ci.awaiting_approval"

  val review                 = s"$change.review"
  val reviewApproved         = s"$review.approved"
  val reviewChangesRequested = s"$review.changes_requested"
  val reviewCommented        = s"$review.commented"
  val reviewDismissed        = s"$review.dismissed"

  val comment        = s"$change.comment"
  val generalComment = s"$comment.general"
  val inlineComment  = s"$comment.inline"
  val reaction       = s"$change.reaction"

  val branch       = s"$root.branch"
  val branchPushed = s"$branch.pushed"

  val repository = s"$root.repository"
  val tag        = s"$repository.tag"
  val tagCreated = s"$tag.created"

  /** How a subject of `kind` is written. */
  def written(kind: String): String =
    if kind == change then
      val path = forge match
        case Forge.GitHub => "/pull/123"
        case Forge.GitLab => "/-/merge_requests/123"
      s"the $changeNoun's URL, such as $example$path"
    else if kind == branch then s"the branch's URL, such as $example${forge.pagePrefix}/tree/main"
    else if kind == repository then s"the repository's URL, or any page in it, such as $example"
    else s"one of ${List(change, branch, repository).mkString(", ")}, not $kind"

  private val commits    = List(Attribute("from", "the commit before"), Attribute("to", "the commit after"))
  private val discussion = List(Attribute("author", "who wrote it"), Attribute("body", "its text, as the forge shows it"))

  val tree: EventType = EventType(
    root,
    s"${forge.toString}, read with the $cli CLI",
    children = List(
      EventType(
        change,
        "it is merged, closed or reopened, CI finishes on a commit, its latest commit changes, or it gets a " +
          (if forge == Forge.GitHub then "review, " else "") + "comment or reaction",
        subject = Some(SubjectKind(written(change), endsWhen = Some("it is merged or closed"))),
        children = List(
          EventType(merged, "it is merged"),
          EventType(closed, "it is closed without being merged"),
          EventType(reopened, "it is reopened"),
          EventType(pushed, "its latest commit changes: a push, rebase or force-push", attributes = commits),
          EventType(
            ci,
            "CI finishes on a commit with a new result, with the checks it counted",
            attributes = List(Attribute("sha", "the commit")),
            children = List(
              EventType(ciPassed, "CI passes on a commit"),
              EventType(ciFailed, "CI fails on a commit"),
              EventType(ciCanceled, "CI is canceled on a commit")
            ) ++ Option.when(forge == Forge.GitHub)(
              EventType(ciAwaitingApproval, "CI on a commit waits for a maintainer to approve its workflow runs")
            )
          )
        ) ++ Option.when(forge == Forge.GitHub)(
          EventType(
            review,
            "someone reviews it, with the review's text",
            attributes = discussion,
            children = List(
              EventType(reviewApproved, "someone approves it"),
              EventType(reviewChangesRequested, "someone requests changes to it"),
              EventType(reviewCommented, "someone reviews it with a comment and no verdict"),
              EventType(reviewDismissed, "someone reviews it, and the review is dismissed before bb reads it")
            )
          )
        ) ++ List(
          EventType(
            comment,
            "someone comments on it, with the comment's text",
            attributes = discussion,
            children = List(
              EventType(generalComment, s"someone comments on the $changeNoun as a whole"),
              EventType(inlineComment, "someone comments on a line of its diff", attributes = List(Attribute("path", "the file")))
            )
          ),
          EventType(
            reaction,
            s"someone reacts to the $changeNoun itself with an emoji",
            attributes = List(Attribute("author", "who reacted"), Attribute("emoji", "the emoji's name, such as +1"))
          )
        )
      ),
      EventType(
        branch,
        "it gets new commits",
        subject = Some(SubjectKind(written(branch))),
        children = List(EventType(branchPushed, "it moves, with the new commits' subjects", attributes = commits))
      ),
      EventType(
        repository,
        "a tag is created in it",
        subject = Some(SubjectKind(written(repository))),
        children = List(
          EventType(
            tag,
            "a tag is created in it",
            children = List(EventType(tagCreated, "a new tag appears in it", attributes = List(Attribute("name", "the tag's name"))))
          )
        )
      )
    )
  )

object ForgeTypes:
  val gitHub = ForgeTypes(Forge.GitHub)
  val gitLab = ForgeTypes(Forge.GitLab)
