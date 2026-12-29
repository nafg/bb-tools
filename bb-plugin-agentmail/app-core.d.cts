// Hand-maintained declarations for the Scala.js frontend core (app-core.cjs,
// built from the agentmail-app Bleep project — see package.json "build").
import type * as React from "react";

export type RpcCall = (method: string, input: unknown) => Promise<unknown>;

export interface PanelCoreProps {
  threadId: string;
  call: RpcCall;
  /** Increment to make the panel refetch (realtime change signal). */
  signal: number;
}

export interface DirectiveCoreProps {
  draft?: string;
  /** The thread whose message holds the directive. */
  threadId: string;
  call: RpcCall;
  /** Increment to make the card refetch (realtime change to its draft). */
  signal: number;
  /** Opens the Email panel of `threadId`, titled with its title, beside the current thread. */
  openEmailPanel: (threadId: string, threadTitle: string | null) => void;
}

export interface EmailPageCoreProps {
  call: RpcCall;
  /** Increment to make the page refetch (realtime change to any email). */
  signal: number;
  /** The email thread shown; empty for none. */
  selected: string;
  select: (emailThreadId: string) => void;
  openThread: (threadId: string) => void;
}

export const EmailPage: React.FC<EmailPageCoreProps>;
export const EmailPanel: React.FC<PanelCoreProps>;
export const AgentmailDirective: React.FC<DirectiveCoreProps>;
