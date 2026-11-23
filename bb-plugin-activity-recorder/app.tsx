// Frontend entry: an invisible probe in each thread pane reports when that
// pane is being viewed, and the composer's bottom row shows the thread's
// attention today as a timer that runs while its pane counts. The tracking
// itself lives in the Scala.js core (app-core.cjs).
import { useEffect, useRef, useState, useSyncExternalStore } from "react";
import { definePluginApp, useComposer, useRpc, useSidebarSplitLayout } from "@get-bb/plugin-sdk/app";
import { createViewTracker, type PaneHandle, type ViewTracker } from "./app-core.cjs";

// Plain fetch so a final report can use `keepalive` and finish after the
// page goes away.
async function report(input: unknown, keepalive: boolean): Promise<unknown> {
  const response = await fetch("/api/v1/plugins/activity-recorder/rpc/reportView", {
    method: "POST",
    headers: { "content-type": "application/json" },
    body: JSON.stringify(input),
    keepalive,
  });
  const envelope = (await response.json()) as
    | { ok: true; result: unknown }
    | { ok: false; error?: { message?: string } };
  if (!envelope.ok) throw new Error(envelope.error?.message ?? "reportView failed");
  return envelope.result;
}

// One tracker per browser tab: it listens for input and visibility once.
let tracker: ViewTracker | null = null;
function getTracker(): ViewTracker {
  if (!tracker) tracker = createViewTracker({ report });
  return tracker;
}

// The static total is re-read this often, and whenever recording flips, to
// pick up attention recorded elsewhere (speech, a reply read aloud).
const RefreshMs = 60_000;

function startOfToday(): number {
  const now = new Date();
  return new Date(now.getFullYear(), now.getMonth(), now.getDate()).getTime();
}

function formatElapsed(ms: number): string {
  const seconds = Math.floor(ms / 1000);
  const h = Math.floor(seconds / 3600);
  const m = Math.floor((seconds % 3600) / 60);
  const s = seconds % 60;
  const mm = m.toString().padStart(2, "0");
  const ss = s.toString().padStart(2, "0");
  return h > 0 ? `${h}:${mm}:${ss}` : `${m}:${ss}`;
}

/** The thread's attention today, as the recorder has it. */
function useTodayTotal(threadId: string, recording: boolean): { ms: number; at: number } | null {
  const rpc = useRpc();
  const [total, setTotal] = useState<{ ms: number; at: number } | null>(null);
  useEffect(() => {
    let cancelled = false;
    const load = async () => {
      const from = startOfToday();
      const at = Date.now();
      try {
        const result = (await rpc.call("intervals", {
          from,
          to: from + 86_400_000,
          threadIds: [threadId],
        })) as { intervals: { start: number; end: number }[] };
        if (cancelled) return;
        const ms = result.intervals.reduce((sum, i) => sum + (i.end - i.start), 0);
        setTotal({ ms, at });
      } catch {
        // Leave the last total standing; the next refresh retries.
      }
    };
    void load();
    const timer = setInterval(() => void load(), RefreshMs);
    return () => {
      cancelled = true;
      clearInterval(timer);
    };
  }, [rpc, threadId, recording]);
  return total;
}

/**
 * Which threads have a pane counting as viewed right now. Probes write it;
 * timers read it.
 */
const recordingThreads = (() => {
  const counts = new Map<string, number>();
  const listeners = new Set<() => void>();
  return {
    /** One more (or, with -1, one fewer) of `threadId`'s panes is recording. */
    add(threadId: string, delta: 1 | -1): void {
      const next = (counts.get(threadId) ?? 0) + delta;
      if (next > 0) counts.set(threadId, next);
      else counts.delete(threadId);
      for (const listener of listeners) listener();
    },
    has: (threadId: string): boolean => counts.has(threadId),
    subscribe(listener: () => void): () => void {
      listeners.add(listener);
      return () => listeners.delete(listener);
    },
  };
})();

/** Follows one thread pane for the tracker. Renders nothing. */
function PaneProbe({ threadId }: { threadId: string }) {
  const layout = useSidebarSplitLayout();
  const focused =
    layout === null || layout.panes.some((pane) => pane.threadId === threadId && pane.isFocused);
  const handle = useRef<PaneHandle | null>(null);
  useEffect(() => {
    const pane = getTracker().attach(threadId);
    handle.current = pane;
    let recording = false;
    const sync = () => {
      if (pane.recording() === recording) return;
      recording = !recording;
      recordingThreads.add(threadId, recording ? 1 : -1);
    };
    sync();
    const unsubscribe = pane.subscribe(sync);
    return () => {
      unsubscribe();
      pane.dispose();
      if (recording) recordingThreads.add(threadId, -1);
      handle.current = null;
    };
  }, [threadId]);
  useEffect(() => {
    handle.current?.setFocused(focused);
  }, [threadId, focused]);
  return null;
}

/** The thread's attention today, in its composer's bottom row. */
function TodayTimer() {
  const { scope } = useComposer();
  return scope.kind === "thread" ? <ThreadTimer threadId={scope.threadId} /> : null;
}

function ThreadTimer({ threadId }: { threadId: string }) {
  const recording = useSyncExternalStore(recordingThreads.subscribe, () => recordingThreads.has(threadId));
  const total = useTodayTotal(threadId, recording);
  // Re-render each second while the timer runs.
  const [, setTick] = useState(0);
  useEffect(() => {
    if (!recording) return;
    const timer = setInterval(() => setTick((n) => n + 1), 1000);
    return () => clearInterval(timer);
  }, [recording]);

  if (total === null) return null;
  const elapsed = total.ms + (recording ? Date.now() - total.at : 0);
  return (
    <span
      className={`flex items-center gap-1 font-mono text-xs tabular-nums ${recording ? "text-foreground" : "text-muted-foreground"}`}
      title={recording ? "Attention on this thread today; counting while this pane is viewed" : "Attention on this thread today; not counting now"}
      aria-live="off"
    >
      <span aria-hidden="true" className={recording ? "text-destructive" : "opacity-40"}>
        ●
      </span>
      {formatElapsed(elapsed)}
    </span>
  );
}

export default definePluginApp((app) => {
  // A header row that renders nothing: it mounts once per visible thread
  // pane, split panes included, which is what the tracker follows.
  app.slots.experimental_threadHeaderRow({
    id: "view-probe",
    component: PaneProbe,
  });
  app.composer.customize({
    id: "attention-today",
    scopes: ["thread"],
    actions: [{ id: "timer", component: TodayTimer }],
  });
  app.contentScripts.register({
    id: "view-tracker",
    mount() {
      return () => {
        tracker?.dispose();
        tracker = null;
      };
    },
  });
});
