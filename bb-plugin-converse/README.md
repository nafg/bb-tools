# bb-plugin-converse

Two-way voice conversations with bb agent threads. The mic button in the
sidebar's footer, or Ctrl+Alt+V, starts a voice session: the browser listens
continuously, detects
utterances with Silero V5 speech detection, transcribes them through bb's voice
transcription, sends the text into the thread (steering the agent if it is
mid-turn), and speaks each of the agent's messages as it finishes one. Speaking
over the reply (barge-in) pauses playback at once.

While a session is on, the footer mic is colored by what it is doing (green
while it listens, red while you are recorded, gray while paused), and the message box speech goes to
has a thin line above it showing how strongly the microphone hears speech,
red from where it counts as speech, with a **Stop voice** button that ends the
session without opening the sidebar. A session that ends on its own (the
microphone dropped, another window took over) says why above the message box
in view, until dismissed.

## Pausing and keyboard commands

The speaking banner's pause button, or the **Converse: pause or resume** command
(Ctrl+Alt+P; ⌘⌥P on macOS), pauses a running session without ending it:
nothing said while paused is recorded (speech being captured at that moment is
dropped), and replies wait, the one playing stopped where it was. Resuming goes
on with the reply from there and listens again. Messages the agent finishes
while paused are spoken once resumed, and a recording already finished before
the pause is still sent.

While a reply is spoken, playing or paused, the speaking banner's back and
forward buttons, or these commands, move through it a sentence at a time (a long
sentence the speech provider takes in parts counts each part):

- **Converse: back a sentence** (Ctrl+Alt+←) starts the sentence over, or goes
  to the one before when it has played under 2 seconds or none is playing, so
  pressing it again keeps going back;
- **Converse: forward a sentence** (Ctrl+Alt+→) skips to the next one;
- **Converse: skip the rest of this reply** (Ctrl+Alt+↓) goes on to the next
  reply waiting, if any.

Moved while paused, the reply stays paused at the new place.

**Converse: turn voice conversation on or off** (Ctrl+Alt+V; ⌘⌥V) starts a
session for the thread in view, or ends the running one. All these commands
are in bb's command palette, where their keys can be changed.

The conversation logic is a port of
[claude-converse](https://github.com/nafg/claude-converse)'s core (sentence
chunking, markdown cleanup, generation-based cancellation)
onto browser audio APIs and the bb plugin SDK.

## Layout

- `converse/` — plugin backend (Scala.js): RPC (session lease, utterance
  transcription + delivery), thread event handlers that publish a speak
  signal for each message the agent finishes and end the reply when its turn
  ends or fails, and an optional server-side TTS proxy route.
- `converse-app/` — frontend core (Scala.js): microphone/audio-graph
  ownership, Silero VAD driving, preview capture, upload, playback queue with
  prefetch, and barge-in. Exports `createController` consumed by `app.tsx`.
- `converse-core/` — pure shared logic (cross-built JVM/JS): speech-detector
  segment state, `Speech` (markdown cleanup + sentence chunking), and the
  voice check's verdicts and voice profile.
- `converse-core-test/` — munit tests for the pure logic (JVM and Scala.js).
- `app.tsx` — React shell around the Scala.js controller: composer banners
  that report the thread in view, ring the message box of the thread speech
  goes to and show its live transcript, mic level line and stop button, and
  say which thread is speaking; the sidebar footer's voice button; the
  keyboard commands; the settings sections; and the content script that
  badges the sidebar rows of the threads speech goes to and comes from.

## Build and install

```sh
npm run build          # bleep-links server.js and app-core.cjs
bb plugin install .    # from this directory
```

## Settings

- **Speech synthesis** — `browser` (speechSynthesis, zero config, default);
  `pocket-tts` (a local Pocket TTS the plugin starts and stops); `qwen3-tts`
  (a local Qwen3-TTS 1.7B CustomVoice the plugin starts and stops: the voices
  are its built-in speakers, so a voice holds from sentence to sentence, and a
  word the agent puts between *asterisks* is stressed; it takes about 2.1 GB
  of the GPU, so Parakeet runs on the CPU while it is the provider);
  `chatterbox-nano` (a local Chatterbox Nano the plugin starts and stops, on
  the GPU, where it takes about 2.1 GB, so Parakeet runs on the CPU while it
  is the provider; a request takes more of the GPU the longer it is, so a
  sentence of over 30 words goes to it in pieces, cut where a clause ends; if
  the GPU has too little free memory when it starts, or later for a request,
  it runs on the CPU instead, more slowly, until the GPU has had room for it
  for 30 s and it has been quiet for a minute, when the plugin starts it
  afresh on the GPU: besides its built-in voice, a voice
  is the path of a WAV clip of a voice to clone); `google-cloud-tts` (Google's hosted WaveNet voices: a word
  between *asterisks* is stressed through SSML, the first 4 million characters
  a month are free and the plugin counts what it sends; it calls the API with
  gcloud's application default credentials, or with an API key from the
  settings, against the configured project or the one gcloud recorded); or an
  OpenAI-compatible `/v1/audio/speech`
  endpoint (`kokoro`, e.g. a local Kokoro at
  `http://127.0.0.1:8880/v1/audio/speech`, or `openai-compatible` with an API
  key).
- **TTS endpoint / model / voice / API key** — used in `server` mode.
- **Speed** — each provider's own, from 0.5× to 2× its voice's natural pace,
  on its card under Text-to-speech providers: voices differ in how fast they
  speak and in how fast they still sound good. Google, Kokoro, an
  OpenAI-compatible endpoint and the browser's voices speak at that speed
  themselves; Pocket TTS, Qwen3-TTS and Chatterbox Nano cannot, so the page
  speeds their audio up or slows it down as it plays, keeping its pitch
  (waveform-similarity overlap-add). An agent asked to talk faster or slower
  changes the speed of the provider in use with its
  `converse_set_speech_speed` tool; `bb converse speed` reads or sets it from a
  shell. A change applies from the next sentence requested.
- **Minimum speech probability** — Silero probability from 0 to 1 (default
  `0.3`); raise it if background noise triggers recording.
- **End-of-speech silence** — milliseconds of quiet before an utterance is
  submitted (default `3000`). Increase it to allow longer thinking pauses.
- **Continuation wait** — maximum time the agent's
  `converse_wait_for_more_speech` tool blocks for the next utterance (default
  `8000` milliseconds). Speech received during the wait becomes part of the
  current turn instead of a steer.

- **Voice check** — on by default: each recording is compared with the
  user's voice before it is transcribed (see below). **Voice match
  threshold** (default `0.3`): how closely speech must match the user's voice
  to count as theirs; lower it if the user's own speech is set aside, raise
  it if other voices get through.

## Voices that aren't the user's

The microphone also picks up other people: someone talking nearby, the other
side of a call. A local speaker-recognition service (TitaNet-small through
sherpa-onnx, on the CPU, started on demand like Parakeet) scores every
recording in 3-second windows against a profile of the user's voice:

- a recording with no stretch that is clearly another voice is delivered as
  it is;
- other voices are cut out of a recording that also holds the user's, and
  only the rest is transcribed;
- a recording with nothing in the user's voice is transcribed but not
  delivered. It is listed under **Voices that aren't yours** in the
  settings, where it can be sent anyway.

A stretch counts as another voice only when every window over it with sound
in it does, and only when it lasts at least 2 seconds, so the user's own
words near it are kept. Each recording's verdict and per-window matches show
in the recordings lists.

The voice profile is learned from the user's latest delivered recordings with
at least 8 seconds of speech, after leaving out windows far from the rest; it
is learned automatically the first time it is needed, and again on request
(after a change of microphone, say). Until there is one, and whenever the
service cannot be reached, recordings are delivered unchecked.

The check cannot tell the user talking to someone else from the user talking
to the agent: that is the same voice. It also runs only on finished
recordings, so the live transcript shown while speech is captured still
includes other voices.

## Recordings kept for diagnosis

Every recording is kept for 7 days in the `utterances` table of the plugin's
database (`~/.bb/plugins/converse/data.db`), with its transcript and what
decided where it begins and ends: `speech_start_at`, when the detector first
took a frame for speech; `speech_end_at`, the last frame it took for speech;
and `judged_frames`, the detector's speech probability and loudness (RMS) for
every 32 ms frame it judged, from the second of audio kept before speech
began to the frame that ended the recording, each with when it was judged in
milliseconds from `speech_start_at`. The audio begins 1 s before
`speech_start_at`, so its frames can be judged again offline and compared.

## v1 behavior and limits

- One voice session per bb server; starting a session elsewhere (another
  thread, tab, or window) takes over and hard-stops the previous one,
  dropping any not-yet-spoken reply.
- Speech goes to the thread in view: with splits open, the focused pane's
  thread from the moment you click into it; otherwise the thread the app
  shows; on the New thread screen, a new thread in the selected project. An
  utterance keeps the thread it began in even if you switch mid-sentence.
  The message box of the thread speech goes to has a ring, red while you are
  being recorded, and its sidebar row shows a mic.
- While a reply is spoken, the thread in view (with splits open, the focused
  pane's) says above its message box whose reply it is: "This thread is
  speaking" when it is its own, otherwise "Speaking:" and the thread, which
  opens it. The banner has the controls to go back, pause, go forward and skip
  the rest of the reply.
- The sentence being spoken is highlighted in its message, wherever that
  message is on screen (a reply read with "Speak this message" too). Each
  spoken sentence carries its text as the message shows it, before it was
  reworded to be spoken, and that is what is looked for in the message; where
  it is not found (a code block, say), nothing is highlighted. A message
  scrolled off screen is highlighted once it is back.
- A reply is spoken a message at a time, each as the agent finishes it (up
  to about a second later), so text it writes between tool calls is heard
  while it works. A message is never spoken partway through being written.
  The reply-finished chime plays once the turn has ended and its messages
  have been spoken. Subagents' messages are not spoken.
- The speech model's state is reset after each utterance and then every
  second until the next. Left running for a whole session, it came to score
  speech lower than the same model starting fresh, low enough to end an
  utterance in the middle of words.
