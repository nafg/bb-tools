// Frontend entry: thin React shell over the Scala.js core (app-core.cjs).
// Rendering and state for the draft cards (autosave/stale handling), the
// email panel and the message directive card live in the agentmail-app
// Bleep project; this file binds bb's hooks (rpc, realtime, the side panel)
// and passes them in as plain functions, and declares the header action.
import { useEffect, useRef, useState } from "react";
import {
  definePluginApp,
  experimental_THREAD_ACTION_GROUPS,
  experimental_useAppPanel,
  useRealtime,
  useRpc,
  type PluginThreadActionDataInput,
  type PluginThreadActionRegistration,
} from "@get-bb/plugin-sdk/app";
import { AgentmailDirective, EmailPanel, type RpcCall } from "./app-core.cjs";

function useAgentmailRpc(): RpcCall {
  const rpc = useRpc();
  return (method, input) => rpc.call(method as never, input as never);
}

/** Increments when a realtime change lands for this thread; the Scala
 * components refetch when the value moves. */
function useChangeSignal(threadId: string): number {
  const [signal, setSignal] = useState(0);
  useRealtime("agentmail", (payload) => {
    const p = payload as { threadId?: string };
    if (p.threadId === threadId) setSignal((s) => s + 1);
  });
  return signal;
}

const emailTab = { id: "email", context: { kind: "thread" }, availability: "action" } as const;

function useOpenEmailPanel(): () => void {
  const panel = experimental_useAppPanel();
  return () => {
    panel.openTab({ tab: emailTab, title: "Email" });
  };
}

function PanelSlot({ threadId }: { threadId: string; params: unknown }) {
  const call = useAgentmailRpc();
  const signal = useChangeSignal(threadId);
  return <EmailPanel threadId={threadId} call={call} signal={signal} />;
}

function DirectiveSlot({ attributes }: { attributes: Readonly<Record<string, string>> }) {
  const openEmailPanel = useOpenEmailPanel();
  const draft = typeof attributes.draft === "string" ? attributes.draft : undefined;
  return <AgentmailDirective draft={draft} openEmailPanel={openEmailPanel} />;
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
  item: ({ thread, data, experimental_panel }) => {
    const badge = data.get(thread.id);
    if (badge === undefined || (badge.pendingDrafts === 0 && badge.emailThreads === 0)) return null;
    const drafts = badge.pendingDrafts;
    return {
      label: drafts > 0 ? `Email: ${drafts} draft${drafts === 1 ? "" : "s"} to review` : "Email",
      icon: "Mail",
      run: () => {
        experimental_panel.openTab({ tab: emailTab, title: "Email" });
      },
    };
  },
};

export default definePluginApp((app) => {
  app.slots.experimental_tab({
    ...emailTab,
    title: "Email",
    icon: "Mail",
    component: PanelSlot,
  });
  app.slots.experimental_threadAction(emailHeaderAction);
  app.slots.messageDirective({
    id: "agentmail",
    component: DirectiveSlot,
  });
});
