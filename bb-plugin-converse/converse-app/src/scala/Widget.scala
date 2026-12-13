package converseapp

import conversecore.*
import conversecore.VoiceState.{Off, On}

import scala.scalajs.js

/** The floating chrome-level voice widget: a strip fixed at the bottom of the
  * app window, outside any thread surface. Rendered with plain DOM from the
  * content script; styled with the host theme's CSS variables.
  */
object Widget:
  private val MicSvg =
    """<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor"
      | stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">
      |<path d="M12 2a3 3 0 0 0-3 3v7a3 3 0 0 0 6 0V5a3 3 0 0 0-3-3Z"/>
      |<path d="M19 10v2a7 7 0 0 1-14 0v-2"/><line x1="12" x2="12" y1="19" y2="22"/></svg>""".stripMargin

  private val PauseSvg =
    """<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor"
      | stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">
      |<rect x="6" y="4" width="4" height="16" rx="1"/><rect x="14" y="4" width="4" height="16" rx="1"/></svg>""".stripMargin

  private val PlaySvg =
    """<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor"
      | stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">
      |<polygon points="6 3 20 12 6 21 6 3"/></svg>""".stripMargin

  private val BackSvg =
    """<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor"
      | stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">
      |<polygon points="19 20 9 12 19 4 19 20"/><line x1="5" x2="5" y1="19" y2="5"/></svg>""".stripMargin

  private val ForwardSvg =
    """<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor"
      | stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">
      |<polygon points="5 4 15 12 5 20 5 4"/><line x1="19" x2="19" y1="5" y2="19"/></svg>""".stripMargin

  private val Muted   = "var(--muted-foreground, #888)"
  private val Success = "var(--success, #22c55e)"
  private val Alert   = "var(--destructive, #ef4444)"
  private val Primary = "var(--primary, #6366f1)"

  private def phaseLabel(phase: SessionPhase, activity: Option[AgentActivity]): String = phase match
    case SessionPhase.Starting     => "Starting…"
    case SessionPhase.Listening    => "Listening"
    case SessionPhase.Recording    => "Hearing you…"
    case SessionPhase.Transcribing => "Transcribing…"
    case SessionPhase.Speaking     => "Speaking"
    case SessionPhase.Paused       => "Paused"
    case SessionPhase.Waiting =>
      activity match
        case Some(AgentActivity.Tool)           => "Running a tool…"
        case Some(AgentActivity.Generating)     => "Writing…"
        case Some(AgentActivity.AwaitingSpeech) => "Listening for more…"
        case Some(AgentActivity.Reasoning) | None => "Thinking…"

  private def phaseColor(phase: SessionPhase): String = phase match
    case SessionPhase.Starting | SessionPhase.Paused                            => Muted
    case SessionPhase.Listening                                                 => Success
    case SessionPhase.Recording                                                 => Alert
    case SessionPhase.Transcribing | SessionPhase.Waiting | SessionPhase.Speaking => Primary

  /** Mounts the widget into the sidebar, above its footer (anchored on the
    * stable /settings link); re-attaches when bb re-renders the sidebar and
    * hides while it is collapsed. Returns a disposer.
    */
  def mount(ctl: Controller): js.Function0[Unit] =
    val document = js.Dynamic.global.document

    val root = document.createElement("div")
    root.setAttribute("data-converse-widget", "")
    root.style.cssText =
      "font-size:11px;line-height:1.4;margin:4px 8px;" +
        "font-family:var(--font-sans, system-ui, sans-serif);"

    val pill = document.createElement("div")
    pill.style.cssText =
      "display:flex;flex-direction:column;gap:2px;padding:5px 8px;border-radius:10px;" +
        "background:var(--card, var(--background, #1e1e1e));color:var(--card-foreground, inherit);" +
        "border:1px solid var(--border, #4443);"
    val _ = root.appendChild(pill)

    val row = document.createElement("div")
    row.style.cssText = "display:flex;align-items:center;gap:8px;"
    val _ = pill.appendChild(row)

    val button = document.createElement("button")
    button.setAttribute("type", "button")
    button.style.cssText =
      "display:flex;align-items:center;justify-content:center;width:24px;height:24px;" +
        "border-radius:999px;border:none;background:transparent;cursor:pointer;color:inherit;padding:0;"
    button.innerHTML = MicSvg
    val _ = row.appendChild(button)

    val pauseButton = document.createElement("button")
    pauseButton.setAttribute("type", "button")
    pauseButton.style.cssText = button.style.cssText
    pauseButton.onclick = js.Any.fromFunction1((_: js.Any) => ctl.togglePause())
    val _ = row.appendChild(pauseButton)

    // Shown while a reply is being spoken, to move through it.
    def moveButton(svg: String, title: String, move: ReplyMove): js.Dynamic =
      val moveButton = document.createElement("button")
      moveButton.setAttribute("type", "button")
      moveButton.style.cssText = button.style.cssText
      moveButton.innerHTML = svg
      moveButton.setAttribute("title", title)
      moveButton.setAttribute("aria-label", title)
      moveButton.onclick = js.Any.fromFunction1((_: js.Any) => ctl.moveInReply(move))
      val _ = row.appendChild(moveButton)
      moveButton
    val backButton =
      moveButton(BackSvg, "Back: start this sentence over, or the one before if it has just started", ReplyMove.Back)
    val forwardButton = moveButton(ForwardSvg, "Forward: skip to the next sentence", ReplyMove.Forward)

    val label = document.createElement("span")
    label.style.cssText = "white-space:nowrap;"
    val _ = row.appendChild(label)

    val meter = document.createElement("span")
    meter.style.cssText =
      "display:inline-block;width:32px;height:4px;border-radius:999px;overflow:hidden;" +
        "background:var(--border, #4443);flex-shrink:0;"
    val meterFill = document.createElement("span")
    meterFill.style.cssText = "display:block;height:100%;border-radius:999px;width:0%;"
    val _ = meter.appendChild(meterFill)
    val _ = row.appendChild(meter)

    // "<caption> <thread name>" where the name opens the thread.
    def threadReference(caption: String): (js.Dynamic, js.Dynamic) =
      val line = document.createElement("div")
      line.style.cssText = "color:var(--muted-foreground, #888);overflow-wrap:anywhere;"
      val _ = line.appendChild(document.createTextNode(s"$caption "))
      val link = document.createElement("button")
      val _ = link.setAttribute("type", "button")
      link.style.cssText =
        "background:none;border:none;padding:0;font:inherit;color:inherit;" +
          "text-decoration:underline;cursor:pointer;overflow-wrap:anywhere;text-align:left;"
      val _ = line.appendChild(link)
      val _ = pill.appendChild(line)
      (line, link)

    val (speechTarget, speechTargetLink)     = threadReference("Speech goes to:")
    val (speakingSource, speakingSourceLink) = threadReference("Speaking from:")

    val newThreadTarget = document.createElement("div")
    newThreadTarget.style.cssText = "color:var(--muted-foreground, #888);overflow-wrap:anywhere;"
    val _ = pill.appendChild(newThreadTarget)

    val note = document.createElement("div")
    note.style.cssText = "color:var(--destructive, #ef4444);overflow-wrap:anywhere;"
    val _ = pill.appendChild(note)

    button.onclick = js.Any.fromFunction1 { (_: js.Any) =>
      if ctl.voiceState.isOn then ctl.stop() else ctl.startViewed()
    }

    def render(): Unit =
      val snap           = ctl.getSnapshot()
      val state          = ctl.voiceState
      val active         = state.isOn
      val viewed         = snap.viewed.asInstanceOf[String | Null]
      val target         = snap.listeningThread.asInstanceOf[String | Null]
      val targetName     = snap.listeningThreadDisplayName.asInstanceOf[String | Null]
      val speakingThread = snap.speakingThread.asInstanceOf[String | Null]
      val speakingName   = snap.speakingThreadDisplayName.asInstanceOf[String | Null]
      val composeSurface = snap.composeSurface.asInstanceOf[Boolean]
      val newThreadProjectName = snap.newThreadProjectDisplayName.asInstanceOf[String | Null]
      // A message the user should see: a transient notice while on, or why
      // the last session ended while off.
      val message: Option[String] = state match
        case On(_)       => ctl.currentNotice
        case Off(ending) => ctl.currentNotice.orElse(ending.flatMap(_.message))

      val tint = state match
        case On(phase) => phaseColor(phase)
        case Off(_)    => Muted
      button.style.color = tint
      button.setAttribute(
        "title",
        if active then "Voice conversation is on — click to stop"
        else if composeSurface then "Start a voice conversation (speaking starts a new thread)"
        else if viewed == null then "Open a thread to start a voice conversation"
        else "Start a voice conversation (utterances go to the thread you are viewing)"
      )
      button.setAttribute("aria-label", button.getAttribute("title").asInstanceOf[String])
      button.disabled = !active && viewed == null && !composeSurface

      val paused = state == On(SessionPhase.Paused)
      pauseButton.style.display = if active then "flex" else "none"
      pauseButton.style.color = tint
      pauseButton.innerHTML = if paused then PlaySvg else PauseSvg
      pauseButton.setAttribute(
        "title",
        if paused then "Resume: listen again and go on with the reply"
        else "Pause: record nothing and hold replies until you resume"
      )
      pauseButton.setAttribute("aria-label", pauseButton.getAttribute("title").asInstanceOf[String])
      for moveButton <- List(backButton, forwardButton) do
        moveButton.style.display = if active && ctl.replyPlaying then "flex" else "none"
        moveButton.style.color = tint

      label.style.color = tint
      label.textContent = state match
        case On(phase) => phaseLabel(phase, ctl.agentActivity)
        case Off(_)    => "Voice"

      note.style.display = if message.isDefined then "block" else "none"
      message.foreach(note.textContent = _)

      meter.style.display = if active then "inline-block" else "none"
      if active then
        val speechProbability = snap.speechProbability.asInstanceOf[Double]
        val threshold = snap.speechProbabilityThreshold.asInstanceOf[Double]
        val pct       = math.min(100.0, speechProbability * 100.0)
        meterFill.style.width = s"$pct%"
        meterFill.style.background =
          if speechProbability >= threshold then "var(--destructive, #ef4444)"
          else "var(--success, #22c55e)"

      def showReference(line: js.Dynamic, link: js.Dynamic, tid: String | Null, name: String | Null): Unit =
        line.style.display = if tid != null then "block" else "none"
        if tid != null then
          val shown = if name == null then tid else name
          link.textContent = shown
          val _ = link.setAttribute("title", s"Open thread: $shown")
          link.onclick = js.Any.fromFunction1((_: js.Any) => ctl.openThread(tid))

      // On the New thread screen speech starts a thread, so the thread
      // reference gives way to the project it will be created in.
      val startsNewThread = active && (composeSurface || newThreadProjectName != null)
      showReference(speechTarget, speechTargetLink, if active && !startsNewThread then target else null, targetName)
      showReference(speakingSource, speakingSourceLink, speakingThread, speakingName)
      newThreadTarget.style.display = if startsNewThread then "block" else "none"
      if startsNewThread then
        newThreadTarget.textContent =
          if newThreadProjectName == null then "Speech has nowhere to go: pick a project"
          else s"Speech starts a new thread in: $newThreadProjectName"

    render()
    val unsubscribe = ctl.subscribe(() => render())

    // The sidebar is host-owned React DOM: anchor above its footer list (the
    // Settings link is the stable landmark; its href carries the last visited
    // settings page, so match by prefix) and re-attach whenever a re-render
    // drops our node. Hidden while the sidebar is collapsed.
    def attach(): Unit =
      val link = document.querySelector("a[data-sidebar='menu-button'][href^='/settings']")
      if link != null then
        val list = link.closest("ul,ol,[role='list']")
        if list != null && list.parentElement != null then
          val _ = list.parentElement.insertBefore(root, list)

    // The host-rendered fallback toggle (the sidebar footer action in app.tsx,
    // matched by its title) is redundant while this widget is anchored: keep
    // it visible only when the widget has nowhere to dock.
    def syncFallbackToggle(show: Boolean): Unit =
      val selector =
        "button[title='Toggle voice conversation'],button[aria-label='Toggle voice conversation']"
      val buttons = document.querySelectorAll(selector)
      for i <- 0 until buttons.length.asInstanceOf[Int] do
        buttons.item(i).style.display = if show then "" else "none"

    attach()
    syncFallbackToggle(show = !root.isConnected.asInstanceOf[Boolean])
    var reattachQueued = false
    val observer = js.Dynamic.newInstance(js.Dynamic.global.MutationObserver)(
      js.Any.fromFunction2 { (_: js.Any, _: js.Any) =>
        if !root.isConnected.asInstanceOf[Boolean] && !reattachQueued then
          reattachQueued = true
          val _ = js.Dynamic.global.setTimeout(
            js.Any.fromFunction0 { () =>
              reattachQueued = false
              if !root.isConnected.asInstanceOf[Boolean] then attach()
              syncFallbackToggle(show = !root.isConnected.asInstanceOf[Boolean])
            },
            200
          )
        // The host may re-render the footer at any time, recreating the
        // fallback button visible; re-hide it while the widget is anchored.
        else if root.isConnected.asInstanceOf[Boolean] then syncFallbackToggle(show = false)
      }
    )
    val _ = observer.observe(document.body, js.Dynamic.literal("childList" -> true, "subtree" -> true))

    () =>
      val _ = observer.disconnect()
      unsubscribe()
      syncFallbackToggle(show = true)
      val _ = root.remove()
