// Hand-maintained declarations for the Scala.js frontend core (app-core.cjs,
// built from the converse-app Bleep project — see package.json "build").

export interface ConverseSnapshot {
  /** A voice session is running. */
  on: boolean;
  /** What the running session is doing; null while off. */
  phase: "starting" | "listening" | "recording" | "transcribing" | "waiting" | "speaking" | "paused" | null;
  /** Why the last session ended, when the user should know; null while on or after a plain stop. */
  endedBecause: string | null;
  /**
   * The thread speech goes to now: the one the utterance being captured is
   * bound to, else the one the next utterance would go to; null while off or
   * when speech would start a new thread.
   */
  listeningThread: string | null;
  /** Human-readable name of listeningThread. */
  listeningThreadDisplayName: string | null;
  /**
   * The utterance being captured or transcribed and where it goes: an
   * existing thread, or a new thread in a project. It keeps that route even
   * once speech would go elsewhere. Null when there is none.
   */
  utterance: { threadId: string; projectId: null } | { threadId: null; projectId: string } | null;
  /** The thread in view (the focused split pane's, else the route's). */
  viewed: string | null;
  /** The thread whose reply is currently being spoken aloud. */
  speakingThread: string | null;
  /** Human-readable name of the thread whose reply is being spoken aloud. */
  speakingThreadDisplayName: string | null;
  /**
   * The message whose text is being spoken, as the page can find it: an agent message's item id (the end of its
   * timeline row id) or a timeline row id. Null when nothing is spoken, or it is not known.
   */
  speakingMessage: string | null;
  /** The sentence being spoken as the message shows it (no markdown, numbers as written); null when none. */
  speakingSentence: string | null;
  /** The New thread screen is in view, so speech starts a thread instead. */
  composeSurface: boolean;
  /** Project a spoken new thread would be created in now; null when speech would not start one. */
  newThreadProjectId: string | null;
  newThreadProjectDisplayName: string | null;
  /** Per-thread voice selected for the reply currently being spoken. */
  speakingVoice: string | null;
  /** A transient message for the user that is not a session ending. */
  notice: string | null;
  /** What the agent is doing while the session waits on it; null when unknown. */
  activity: "reasoning" | "tool" | "generating" | "awaiting-speech" | null;
  /** The last utterance that was transcribed and sent. */
  heard: string | null;
  /** Preview transcription of the utterance still being spoken. */
  interim: string | null;
  /** What the backend is doing for the session, such as starting a service; null when nothing. */
  progress: string | null;
  /** Silero V5 speech probability for the latest microphone frame. */
  speechProbability: number;
  /** The probability at which Silero considers a frame speech. */
  speechProbabilityThreshold: number;
}

/** One synthesized note as the settings store it. */
export interface SoundCueNoteConfig {
  frequencyHz: number;
  durationSec: number;
  attackSec: number;
  gain: number;
  /** Absent: the note decays from the end of its attack. */
  releaseSec?: number;
  harmonic2: number;
  pinkNoise: number;
  /** Absent: no low-pass filter. */
  lowpassHz?: number;
}

export interface SoundCueRepeatConfig {
  leadInMs: number;
  intervalMs: number;
}

export interface SoundCueConfig {
  enabled: boolean;
  notes: SoundCueNoteConfig[];
  /** Present exactly for repeating cues. */
  repeat: SoundCueRepeatConfig | null;
}

/** What the soundCueSettings rpc returns and updateSoundCueSettings accepts. */
export interface SoundCueSettings {
  /** Master gain, 0–1. */
  volume: number;
  /** By setting key. */
  cues: Record<string, SoundCueConfig & { isDefault?: boolean }>;
}

export interface ConverseStartOptions {
  ttsMode: "browser" | "server";
  /** The speech provider, as the settings name it. */
  ttsProvider: string;
  speechProbabilityThreshold: number;
  endOfSpeechSilenceMs: number;
  soundCues?: SoundCueSettings;
  /** On Android, how call-style output reaches its audio element. */
  callAudioOutput?: "direct" | "webrtc";
  /** How fast the browser's own voices speak, as a multiple of their natural pace. */
  browserVoiceSpeed?: number;
}

export interface ConverseController {
  start(threadId: string, opts: ConverseStartOptions): void;
  /** Start a session targeting the thread currently in view. */
  startViewed(): void;
  stop(): void;
  /** Pause the running session (it records nothing and holds replies), or resume it when paused. */
  togglePause(): void;
  /** Start the sentence being spoken over, or go back to the one before when it has only just started. */
  skipBack(): void;
  /** Skip to the next sentence of the reply being spoken. */
  skipForward(): void;
  /** Skip the rest of the reply being spoken, on to the next one waiting. */
  skipReply(): void;
  /** Play one cue's configured sound on demand, ignoring whether it is enabled. */
  previewCue(settingKey: string): void;
  /**
   * Play an unsaved cue configuration exactly as a session would; a repeating
   * cue keeps sounding until stopAudition. Returns why it was rejected, or null.
   */
  auditionCue(settingKey: string, config: SoundCueConfig): string | null;
  stopAudition(): void;
  /** Every sound cue, in display order. */
  soundCues: { key: string; label: string; repeating: boolean }[];
  /** End the session because the plugin's frontend is unloading; the next mount resumes it. */
  teardown(): void;
  /** Bring back the session a previous frontend generation was unloaded under. */
  resumeInterruptedSession(): void;
  /** Store the effective settings used by startViewed. */
  configure(opts: ConverseStartOptions): void;
  /** Speak text without starting or advancing a voice session. */
  /** `messageRowId` is the timeline row of the message on the page, whose spoken sentence is then highlighted. */
  replay(text: string, sourceThreadId: string, messageRowId?: string): Promise<void>;
  /**
   * Where `sentence` is in `page` (the text of a message on the page): [start, end) offsets, the first at or after
   * `from`, else the first anywhere; letters and digits compared, case set aside. Null when it is not there.
   */
  findShownSentence(page: string, sentence: string, from: number): [number, number] | null;
  handleSignal(payload: unknown): void;
  /** Report the thread in view (the focused split pane's, else the route's); utterances route here. */
  noteViewed(threadId: string): void;
  /** Supply current sidebar names for identifying routing and playback. */
  setThreadDisplayNames(namesByThreadId: Record<string, string>): void;
  setProjectDisplayNames(namesByProjectId: Record<string, string>): void;
  /** Report that the New thread screen is in view with the given project selected. */
  noteComposeSurface(projectId: string | null): void;
  leaveComposeSurface(): void;
  /** Supply the host's thread navigation, so a thread voice starts is opened. */
  setNavigateToThread(navigate: (threadId: string) => void): void;
  subscribe(onChange: () => void): () => void;
  getSnapshot(): ConverseSnapshot;
}

export function createController(deps: {
  rpcCall: (method: string, input: unknown, options?: { keepalive?: boolean }) => Promise<unknown>;
  createMicVad: (options: Record<string, unknown>) => Promise<unknown>;
  encodeWav: (audio: Float32Array) => ArrayBuffer;
}): ConverseController;
