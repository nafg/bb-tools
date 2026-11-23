// Frontend entry: an invisible probe in each thread pane reports when that
// pane is being viewed, and the composer's bottom row shows the thread's
// attention today as a timer that runs while its pane counts. The tracking
// itself lives in the Scala.js core (app-core.cjs).
import { useEffect, useLayoutEffect, useRef, useState, useSyncExternalStore } from "react";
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

function formatMinutes(ms: number): string {
  const minutes = Math.floor(ms / 60_000);
  const h = Math.floor(minutes / 60);
  return h > 0 ? `${h}h${(minutes % 60).toString().padStart(2, "0")}` : `${minutes}m`;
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

/** How much of the timer its composer row has room for, largest first. */
type TimerFit = "full" | "minutes" | "hidden";
const SmallerFit: Record<TimerFit, TimerFit> = { full: "minutes", minutes: "hidden", hidden: "hidden" };

/** Taller than one composer row: the climb from the timer to its row stops below this. */
const RowMaxHeightPx = 72;

/** The composer row holding `own`: its outermost ancestor still one row high. */
function rowOf(own: HTMLElement): HTMLElement {
  let row = own;
  for (let parent = own.parentElement; parent; parent = parent.parentElement) {
    if (parent.getBoundingClientRect().height > RowMaxHeightPx) break;
    row = parent;
  }
  return row;
}

/** The widths of everything in `row` other than `own` and its containers. */
function neighbourWidths(row: HTMLElement, own: HTMLElement): Map<HTMLElement, number> {
  const widths = new Map<HTMLElement, number>();
  for (const el of row.querySelectorAll("*")) {
    if (el instanceof HTMLElement && !el.contains(own) && !own.contains(el)) widths.set(el, el.clientWidth);
  }
  return widths;
}

/** Whether anything in `row` is cut off and narrower than it was at `before`. */
function cutsOffMoreThan(before: Map<HTMLElement, number>, row: HTMLElement, own: HTMLElement): boolean {
  for (const [el, width] of neighbourWidths(row, own)) {
    if (el.scrollWidth <= width + 1 || width >= (before.get(el) ?? Infinity)) continue;
    const style = getComputedStyle(el);
    if (style.overflowX !== "visible" || style.textOverflow === "ellipsis") return true;
  }
  return false;
}

/**
 * The thread's attention today, as much of it as fits: minutes and seconds,
 * then minutes only, then nothing, so it never cuts off the model name or
 * anything else in the row any further than the row does with the timer
 * hidden (bb collapses some controls on purpose, and clips the model name
 * where it is tight). Whenever the row changes width, or content other than
 * the timer's own, it measures again.
 */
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

  const ref = useRef<HTMLSpanElement>(null);
  // `widthsWhenHidden` is null until the row is measured with the timer
  // hidden, which is how each fitting starts.
  const [fit, setFit] = useState<TimerFit>("hidden");
  const widthsWhenHidden = useRef<Map<HTMLElement, number> | null>(null);
  const [refits, setRefits] = useState(0);
  useEffect(() => {
    const own = ref.current;
    if (!own) return;
    const row = rowOf(own);
    let frame = 0;
    const refit = () => {
      cancelAnimationFrame(frame);
      frame = requestAnimationFrame(() => {
        widthsWhenHidden.current = null;
        setFit("hidden");
        setRefits((n) => n + 1);
      });
    };
    // Only width: the timer's own form can change the row's height, by wrapping.
    let width = row.getBoundingClientRect().width;
    const resizes = new ResizeObserver(() => {
      const now = row.getBoundingClientRect().width;
      if (now !== width) {
        width = now;
        refit();
      }
    });
    resizes.observe(row);
    // A node the timer replaced is no longer connected, and so not inside `own` either.
    const mutations = new MutationObserver((records) => {
      if (records.some((record) => record.target.isConnected && !own.contains(record.target))) refit();
    });
    mutations.observe(row, { childList: true, characterData: true, subtree: true });
    return () => {
      cancelAnimationFrame(frame);
      resizes.disconnect();
      mutations.disconnect();
    };
  }, []);

  const elapsed = total === null ? null : total.ms + (recording ? Date.now() - total.at : 0);
  const text = elapsed === null || fit === "hidden" ? "" : fit === "full" ? formatElapsed(elapsed) : formatMinutes(elapsed);
  // Runs before paint, so the forms that do not fit are never seen.
  useLayoutEffect(() => {
    const own = ref.current;
    if (!own) return;
    const row = rowOf(own);
    if (widthsWhenHidden.current === null) {
      widthsWhenHidden.current = neighbourWidths(row, own);
      setFit("full");
    } else if (text !== "" && cutsOffMoreThan(widthsWhenHidden.current, row, own)) {
      setFit(SmallerFit[fit]);
    }
  }, [fit, refits, text]);

  return (
    <span
      ref={ref}
      className={`flex items-center gap-1 font-mono text-xs tabular-nums ${recording ? "text-foreground" : "text-muted-foreground"}`}
      title={recording ? "Attention on this thread today; counting while this pane is viewed" : "Attention on this thread today; not counting now"}
      aria-live="off"
    >
      {text !== "" && (
        <>
          <span aria-hidden="true" className={recording ? "text-destructive" : "opacity-40"}>
            ●
          </span>
          {text}
        </>
      )}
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
