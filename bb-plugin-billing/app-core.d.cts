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
  /** Route remainder inside the plugin panel: "" for the review, "report" for reports. */
  subPath: string;
  navigate: (subPath: string) => void;
  openThread: (threadId: string) => void;
  /** The latest message on the billing channel, or null before any arrived. */
  event: RealtimeEvent | null;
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

export const ReviewPage: React.FC<ReviewPageCoreProps>;
export const SendThreadForm: React.FC<SendThreadFormCoreProps>;
export const AssignPanel: React.FC<AssignPanelCoreProps>;
