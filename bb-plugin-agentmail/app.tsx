// Frontend entry: thin React shell over the Scala.js core (app-core.cjs).
// Rendering and state for the draft cards (autosave/stale handling), the
// email panel, the Email page and the message directive card live in the
// agentmail-app Bleep project; this file binds bb's hooks (rpc, realtime, the
// side panel, navigation) and passes them in as plain functions, and declares
// the header action and the navigation badge.
import { useEffect, useRef, useState } from "react";
import {
  definePluginApp,
  experimental_THREAD_ACTION_GROUPS,
  experimental_useAppPanel,
  useBbNavigate,
  useRealtime,
  useRpc,
  type ExperimentalBadge,
  type PluginMessageDirectiveProps,
  type PluginThreadActionDataInput,
  type PluginThreadActionRegistration,
} from "@get-bb/plugin-sdk/app";
import { AgentmailDirective, EmailPage, EmailPanel, type RpcCall } from "./app-core.cjs";

function useAgentmailRpc(): RpcCall {
  const rpc = useRpc();
  return (method, input) => rpc.call(method as never, input as never);
}

/** Increments when a realtime change lands that `matches`; the Scala
 * components refetch when the value moves. */
function useChangeSignal(matches: (change: { threadId?: string; draftId?: string }) => boolean): number {
  const [signal, setSignal] = useState(0);
  useRealtime("agentmail", (payload) => {
    if (matches(payload as { threadId?: string; draftId?: string })) setSignal((s) => s + 1);
  });
  return signal;
}

const emailTab = { id: "email", context: { kind: "thread" }, availability: "action" } as const;

/** The Email tab's params when it shows another thread's email than the
 * thread whose side panel it is in, as a draft card in a parent thread opens it. */
type EmailTabParams = { threadId: string };

function emailThreadOf(params: unknown): string | undefined {
  const threadId = (params as Partial<EmailTabParams> | null)?.threadId;
  return typeof threadId === "string" ? threadId : undefined;
}

/** Opens the Email tab for `threadId` in the side panel of `currentThreadId`. */
function useOpenEmailPanel(currentThreadId: string): (threadId: string, threadTitle: string | null) => void {
  const panel = experimental_useAppPanel();
  return (threadId, threadTitle) => {
    if (threadId === currentThreadId) panel.openTab({ tab: emailTab, title: "Email" });
    else {
      const params: EmailTabParams = { threadId };
      // The tab's mail icon says it is email; the title says whose.
      panel.openTab({ tab: emailTab, title: threadTitle ?? "Another thread's email", params });
    }
  };
}

function PanelSlot({ threadId, params }: { threadId: string; params: unknown }) {
  const shownThreadId = emailThreadOf(params) ?? threadId;
  const call = useAgentmailRpc();
  const signal = useChangeSignal((change) => change.threadId === shownThreadId);
  return <EmailPanel threadId={shownThreadId} call={call} signal={signal} />;
}

function DirectiveSlot({ attributes, message }: PluginMessageDirectiveProps) {
  const draft = typeof attributes.draft === "string" ? attributes.draft : undefined;
  const call = useAgentmailRpc();
  const signal = useChangeSignal((change) => draft !== undefined && change.draftId === draft);
  const openEmailPanel = useOpenEmailPanel(message.threadId);
  return (
    <AgentmailDirective
      draft={draft}
      threadId={message.threadId}
      call={call}
      signal={signal}
      openEmailPanel={openEmailPanel}
    />
  );
}

/** The backend's `emailBadge` result for one bb thread. */
type EmailBadge = { pendingDrafts: number; emailThreads: number };

/**
 * The email badge of each thread whose header is on screen, fetched once per
 * thread and again when a realtime change lands for it. A thread whose fetch
 * failed has no entry, and is fetched again when it next comes on screen.
 */
function useEmailBadges({ threadIds }: PluginThreadActionDataInput): ReadonlyMap<string, EmailBadge> {
  const call = useAgentmailRpc();
  const callRef = useRef(call);
  callRef.current = call;
  const requested = useRef(new Set<string>());
  const [badges, setBadges] = useState<ReadonlyMap<string, EmailBadge>>(() => new Map());
  const load = (threadId: string) => {
    requested.current.add(threadId);
    callRef.current("emailBadge", { threadId }).then(
      (badge) => setBadges((prev) => new Map(prev).set(threadId, badge as EmailBadge)),
      () => {
        requested.current.delete(threadId);
        setBadges((prev) => {
          const next = new Map(prev);
          next.delete(threadId);
          return next;
        });
      },
    );
  };
  useEffect(() => {
    for (const threadId of threadIds) if (!requested.current.has(threadId)) load(threadId);
  }, [threadIds]);
  useRealtime("agentmail", (payload) => {
    const threadId = (payload as { threadId?: string }).threadId;
    if (threadId !== undefined && requested.current.has(threadId)) load(threadId);
  });
  return badges;
}

/** In the thread header while the thread has email: opens the Email panel. */
const emailHeaderAction: PluginThreadActionRegistration<ReadonlyMap<string, EmailBadge>> = {
  id: "email",
  title: "Email",
  icon: "Mail",
  group: experimental_THREAD_ACTION_GROUPS.open,
  placement: "header",
  useData: useEmailBadges,
  item: ({ thread, data, panel }) => {
    const badge = data.get(thread.id);
    if (badge === undefined || (badge.pendingDrafts === 0 && badge.emailThreads === 0)) return null;
    const drafts = badge.pendingDrafts;
    return {
      label: drafts > 0 ? `Email: ${drafts} draft${drafts === 1 ? "" : "s"} to review` : "Email",
      icon: "Mail",
      run: () => {
        panel.openTab({ tab: emailTab, title: "Email" });
      },
    };
  },
};

const PAGE_PATH = "email";

function PageSlot({ subPath }: { subPath: string }) {
  const call = useAgentmailRpc();
  const navigate = useBbNavigate();
  const signal = useChangeSignal(() => true);
  return (
    <EmailPage
      call={call}
      signal={signal}
      selected={decodeURIComponent(subPath)}
      select={(emailThreadId) => navigate.toPluginPanel(PAGE_PATH, { subPath: emailThreadId })}
      openThread={(threadId) => navigate.toThread(threadId)}
    />
  );
}

const BADGE_REFRESH_MS = 5 * 60_000;

/** The backend's `inboxCount` result. */
type InboxCount = { count: number; urgent: boolean };

/** How many email threads are in the user's inbox: critical once one is urgent. */
function useInboxBadge(): ExperimentalBadge | null {
  const call = useAgentmailRpc();
  const callRef = useRef(call);
  callRef.current = call;
  const signal = useChangeSignal(() => true);
  const [inbox, setInbox] = useState<InboxCount>({ count: 0, urgent: false });
  useEffect(() => {
    const load = () =>
      callRef.current("inboxCount", {}).then(
        (result) => setInbox(result as InboxCount),
        // The last count stays: a failed refresh doesn't mean that the inbox is empty.
        () => {},
      );
    void load();
    // An email becomes urgent with time alone, with no change to signal it.
    const timer = window.setInterval(load, BADGE_REFRESH_MS);
    return () => window.clearInterval(timer);
  }, [signal]);
  if (inbox.count === 0) return null;
  return {
    count: inbox.count,
    tone: inbox.urgent ? "critical" : "warning",
    label: `${inbox.count} ${inbox.count === 1 ? "email" : "emails"} in your inbox`,
  };
}

export default definePluginApp((app) => {
  app.slots.experimental_tab({
    ...emailTab,
    title: "Email",
    icon: "Mail",
    component: PanelSlot,
  });
  app.slots.navPanel({
    id: "email",
    title: "Email",
    icon: "Mail",
    path: PAGE_PATH,
    component: PageSlot,
    experimental_useBadge: useInboxBadge,
  });
  app.slots.experimental_threadAction(emailHeaderAction);
  app.slots.messageDirective({
    id: "agentmail",
    component: DirectiveSlot,
  });
});
