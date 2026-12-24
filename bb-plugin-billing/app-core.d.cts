// Hand-maintained declarations for the Scala.js frontend core (app-core.cjs,
// built from the billing-app Bleep project — see package.json "build").
import type { JsonValue } from "@get-bb/plugin-sdk/app";
import type * as React from "react";

export type RpcCall = (method: string, input: unknown) => Promise<unknown>;

/** A message the backend published on the billing channel; `seq` counts them, so a repeat of one payload is new. */
export interface RealtimeEvent {
  seq: number;
  payload: unknown;
}

export interface ReviewPageCoreProps {
  call: RpcCall;
  /** The rest of the address inside the plugin's page: its tab, and what is open in it. "" is the first tab. */
  subPath: string;
  navigate: (subPath: string) => void;
  openThread: (threadId: string) => void;
  /** The last messages on the billing channel, oldest first. */
  events: RealtimeEvent[];
}

export interface AssignPanelCoreProps {
  threadId: string;
  call: RpcCall;
}

export interface SendThreadFormCoreProps {
  /** The `plan` result the backend attached to the interaction. */
  plan: unknown;
  submit: (value: JsonValue) => void;
  cancel: () => void;
}

export interface SharedToDecideCoreProps {
  /** The thread whose time, with that of the threads under it that bill with it, waits on the stretches. */
  threadId: string;
  call: RpcCall;
  openThread: (threadId: string) => void;
  /** The last messages on the billing channel, oldest first. */
  events: RealtimeEvent[];
}

export const ReviewPage: React.FC<ReviewPageCoreProps>;
export const SharedToDecide: React.FC<SharedToDecideCoreProps>;
export const SendThreadForm: React.FC<SendThreadFormCoreProps>;
export const AssignPanel: React.FC<AssignPanelCoreProps>;
