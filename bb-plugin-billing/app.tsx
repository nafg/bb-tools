// Frontend entry: a thin React shell over the Scala.js core (app-core.cjs).
// The Billing page, the per-thread panel and the confirmation form are rendered
// by the billing-app Bleep project; this file binds bb's hooks (rpc,
// navigation) and registers the surfaces.
import {
  definePluginApp,
  useBbNavigate,
  useRealtime,
  useRpc,
  type PluginPendingInteractionProps,
} from "@get-bb/plugin-sdk/app";
import { useState } from "react";
import { AssignPanel, ReviewPage, SendThreadForm, type RealtimeEvent, type RpcCall } from "./app-core.cjs";

const PANEL_PATH = "billing";

function useBillingRpc(): RpcCall {
  const rpc = useRpc();
  return (method, input) => rpc.call(method as never, input as never);
}

/** The last messages the backend published on the billing channel, oldest first; the Scala core decodes them. Several
 * can arrive before a render, so one alone would lose the others. */
function useBillingEvents(): RealtimeEvent[] {
  const [events, setEvents] = useState<RealtimeEvent[]>([]);
  useRealtime("billing", (payload) =>
    setEvents((prev) => [...prev.slice(-99), { seq: (prev.at(-1)?.seq ?? 0) + 1, payload }]),
  );
  return events;
}

function PageSlot({ subPath }: { subPath: string }) {
  const call = useBillingRpc();
  const navigate = useBbNavigate();
  const events = useBillingEvents();
  return (
    <ReviewPage
      call={call}
      subPath={subPath}
      navigate={(next) => navigate.toPluginPanel(PANEL_PATH, { subPath: next })}
      openThread={(threadId) => navigate.toThread(threadId)}
      events={events}
    />
  );
}

// An agent's send opens this in the thread composer; the backend waits for the answer.
function SendThreadSlot({ interaction, submit, cancel }: PluginPendingInteractionProps) {
  return <SendThreadForm plan={interaction.payload} submit={submit} cancel={cancel} />;
}

function ThreadPanelSlot({ threadId }: { threadId: string; params: unknown }) {
  const call = useBillingRpc();
  return <AssignPanel threadId={threadId} call={call} />;
}

export default definePluginApp((app) => {
  app.slots.navPanel({
    id: "billing",
    title: "Billing",
    icon: "billing/receipt",
    path: PANEL_PATH,
    component: PageSlot,
  });
  app.slots.pendingInteraction({
    id: "send-thread",
    component: SendThreadSlot,
  });
  app.slots.experimental_tab({
    id: "billing",
    context: { kind: "thread" },
    availability: "action",
    title: "Billing",
    icon: "billing/receipt",
    component: ThreadPanelSlot,
  });
});
