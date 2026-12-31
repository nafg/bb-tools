// Frontend entry. It adds three things to bb: a section beside a thread with its commits that wait for the user, the review page as a side
// panel tab, and the workload page in the sidebar. The pages are files in page/ that the server serves, shown here in iframes.
import {
  definePluginApp,
  experimental_InfoList as InfoList,
  experimental_InfoSection as InfoSection,
  experimental_ThreadContextCardRow as Row,
  experimental_useAppPanel as useAppPanel,
  experimental_useRpcKeyedQuery as useRpcKeyedQuery,
  experimental_useRpcQuery as useRpcQuery,
  type ExperimentalPanelController,
  type ExperimentalThreadContextCardProps,
  type ExperimentalThreadContextSegmentProps,
  type StandardSchemaV1,
} from "@get-bb/plugin-sdk/app";

/** A type for the contract's sake; nothing is checked at run time. */
const shape = <T,>(): StandardSchemaV1<T, T> => ({
  "~standard": { version: 1, vendor: "bb-tools", validate: (value) => ({ value: value as T }) },
});

/** A commit that hasn't landed, and what is open about it. */
interface Commit {
  repoId: string;
  sha: string;
  subject: string;
  /** How many blocks aren't approved, with the message as one of them */
  unapproved: number;
  concerns: number;
  questions: number;
  problems: number;
  build: "queued" | "running" | "passed" | "failed" | "unknown" | null;
}
interface Unlanded {
  commits: Commit[];
  /** The ids of the environments that the sub-threads work in, with or without commits. */
  subThreadEnvironments: string[];
  /** Why the commits of a repository aren't there */
  missing: string[];
}
const review = { unlanded: { input: shape<{ thread: string }>(), output: shape<Unlanded>() } };

/** The part of the Git plugin's status that is used here. */
interface GitStatus {
  workspace?: { workingTree: { files: { path: string }[] } };
}
const git = { status: { input: shape<{ keys: string[] }>(), output: shape<Record<string, GitStatus>>() } };

const count = (n: number, word: string) => `${n} ${word}${n === 1 ? "" : "s"}`;

/** What there is to say of a commit, the most serious first. */
const remarks = (c: Commit): string[] =>
  [
    c.build === "failed" && "does not compile",
    c.questions > 0 && count(c.questions, "question"),
    c.problems > 0 && count(c.problems, "problem"),
    c.concerns > 0 && count(c.concerns, "concern"),
    c.unapproved > 0 && `${c.unapproved} left`,
  ].filter((text) => text !== false);

const waitsForUser = (c: Commit) => c.unapproved > 0 || c.questions > 0 || c.build === "failed";

function useWaiting(threadId: string) {
  const { data } = useRpcQuery({ contract: review, method: "unlanded", input: { thread: threadId } });
  if (!data?.commits.length) return null;
  const waiting = data.commits.filter(waitsForUser);
  const approved = data.commits.length - waiting.length;
  return {
    ...data,
    waiting,
    summary: waiting.length === 0 ? "all approved" : `${approved} of ${data.commits.length} approved`,
    questions: data.commits.reduce((sum, c) => sum + c.questions, 0),
  };
}

const pageAddress = (threadId: string, commit?: { repoId: string; sha: string }) =>
  "/api/v1/plugins/review/http/page?" +
  new URLSearchParams({ thread: threadId, ...(commit && { repo: commit.repoId, commit: commit.sha }) });

function openPage(panel: ExperimentalPanelController, threadId: string, commit?: Commit) {
  const address = pageAddress(threadId, commit);
  const opened = panel.openTab({
    tab: { id: "page", context: { kind: "thread" }, availability: "action" },
    key: threadId,
    // The user can have gone to another commit inside the page, so the same address has to open again.
    params: { address, openedAt: Date.now() },
    title: "Review",
  });
  if (!opened) window.open(address, "_blank");
}

function PageTab({ threadId, params }: { threadId: string; params?: unknown }) {
  const { address, openedAt } = (params ?? {}) as { address?: string; openedAt?: number };
  return (
    <iframe
      key={openedAt}
      title="Review page"
      src={address ?? pageAddress(threadId)}
      style={{ width: "100%", height: "100%", border: 0, display: "block" }}
    />
  );
}

function Uncommitted({ environments }: { environments: string[] }) {
  const { data } = useRpcKeyedQuery({ pluginId: "bb--git", contract: git, method: "status", keys: environments });
  const files = environments.flatMap((id) => data?.[id]?.workspace?.workingTree.files ?? []);
  if (files.length === 0) return null;
  return (
    <Row icon="FileText" label={`${count(files.length, "file")} not committed`} title={files.map((f) => f.path).join("\n")} />
  );
}

function ReviewSection({ threadId, environment }: ExperimentalThreadContextCardProps) {
  const panel = useAppPanel();
  const work = useWaiting(threadId);
  if (!work) return null;
  const environments = [...new Set([...(environment ? [environment.id] : []), ...work.subThreadEnvironments])];
  return (
    <InfoSection label="Review" trailing={<span className="text-xs text-muted-foreground">{work.summary}</span>}>
      {work.waiting.length === 0 ? (
        <Row icon="review/clipboard-check" label="Open the review page" onClick={() => openPage(panel, threadId)} />
      ) : (
        <InfoList
          items={work.waiting}
          getKey={(c) => c.repoId + c.sha}
          renderItem={(c) => (
            <li className="list-none">
              <Row
                icon="review/clipboard-check"
                label={c.subject}
                trailing={remarks(c)[0]}
                title={`${c.subject}\n${remarks(c).join(", ")}`}
                onClick={() => openPage(panel, threadId, c)}
              />
            </li>
          )}
        />
      )}
      {environments.length > 0 && <Uncommitted environments={environments} />}
      {work.missing.map((why) => (
        <Row key={why} icon="AlertTriangle" label={why} title={why} />
      ))}
    </InfoSection>
  );
}

function ReviewSummary({ threadId }: ExperimentalThreadContextSegmentProps) {
  const panel = useAppPanel();
  const work = useWaiting(threadId);
  if (!work) return null;
  return (
    <button type="button" onClick={() => openPage(panel, threadId, work.waiting[0])}>
      Review: {work.summary}
      {work.questions > 0 && `, ${count(work.questions, "question")}`}
    </button>
  );
}

const WorkloadPanel = () => (
  <iframe title="Workload" src="/api/v1/plugins/review/http/work" style={{ width: "100%", height: "100%", border: 0, display: "block" }} />
);

export default definePluginApp((app) => {
  app.slots.experimental_threadContextItem({
    id: "waiting",
    title: "Review",
    // Before all of bb's own sections, so right under the Changes row
    group: "0_review",
    card: { section: ReviewSection },
    banner: { summary: ReviewSummary, useVisible: ({ threadId }) => useWaiting(threadId) !== null },
  });
  app.slots.navPanel({ id: "work", title: "Workload", icon: "review/clipboard-check", path: "work", component: WorkloadPanel });
  app.slots.experimental_tab({
    id: "page",
    title: "Review page",
    icon: "review/clipboard-check",
    context: { kind: "thread" },
    availability: "action",
    layout: "flush",
    component: PageTab,
    run: ({ threadId, panel }) => openPage(panel, threadId),
  });
});
