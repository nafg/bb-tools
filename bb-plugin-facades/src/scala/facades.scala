package bbplugin

import scala.scalajs.js

// Handwritten facades for the subset of the bb plugin API this plugin uses.
// Authoritative signatures: types/bb-plugin-sdk.d.ts (regenerate with `bb plugin types`).

@js.native
trait BbApi extends js.Object:
  val pluginId: String              = js.native
  val log: BbLog                    = js.native
  val settings: BbSettingsArea      = js.native
  val storage: BbStorageArea        = js.native
  val background: BbBackgroundArea  = js.native
  val cli: BbCliArea                = js.native
  val agents: BbAgentsArea          = js.native
  val status: BbStatusArea          = js.native
  val ui: BbUiArea                  = js.native
  val events: BbEventsArea          = js.native
  val realtime: BbRealtimeArea      = js.native
  val rpc: BbRpcArea                = js.native
  val http: BbHttpArea              = js.native
  val sdk: BbSdk                    = js.native
  val hosts: BbHosts                = js.native
  val server: BbServer              = js.native
  def onDispose(hook: js.Function0[js.Any]): Unit = js.native

@js.native
trait BbHosts extends js.Object:
  /** args: { contract, experimental_signals? }; calls the plugin's `bb.host` entry. */
  def experimental_client(args: js.Any): BbHostClient = js.native

@js.native
trait BbHostClient extends js.Object:
  /** options: { hostId, signal?, timeoutMs? }. */
  def call(method: String, input: js.Any, options: js.Any): js.Promise[js.Dynamic] = js.native
  /** The handler gets { hostId, payload }. Returns the unsubscribe function. */
  def experimental_onSignal(signal: String, handler: js.Function1[js.Dynamic, Unit]): js.Function0[Unit] = js.native

@js.native
trait BbServer extends js.Object:
  /** Such as `http://127.0.0.1:38886`. */
  val loopbackBaseUrl: String = js.native

@js.native
trait BbLog extends js.Object:
  def debug(message: String): Unit = js.native
  def info(message: String): Unit  = js.native
  def warn(message: String): Unit  = js.native
  def error(message: String): Unit = js.native

@js.native
trait BbSettingsArea extends js.Object:
  def define(descriptors: js.Any): BbSettingsHandle = js.native

@js.native
trait BbSettingsHandle extends js.Object:
  def get(): js.Promise[js.Dynamic] = js.native
  /** The listener gets the new and the previous values. */
  def onChange(listener: js.Function2[js.Dynamic, js.Dynamic, Unit]): Unit = js.native

@js.native
trait BbStorageArea extends js.Object:
  val kv: BbKvStorage                                            = js.native
  def database(): SqliteDb                                       = js.native
  def migrate(db: SqliteDb, statements: js.Array[String]): Unit  = js.native

@js.native
trait BbKvStorage extends js.Object:
  /** Resolves undefined when the key is absent. Values are JSON, ≤256KB. */
  def get(key: String): js.Promise[js.Dynamic]              = js.native
  def set(key: String, value: js.Any): js.Promise[Unit]     = js.native
  def delete(key: String): js.Promise[Unit]                 = js.native

@js.native
trait SqliteDb extends js.Object:
  def prepare(sql: String): SqliteStmt = js.native

@js.native
trait SqliteStmt extends js.Object:
  def run(params: js.Any*): js.Dynamic                = js.native
  def get(params: js.Any*): js.UndefOr[js.Dynamic]    = js.native
  def all(params: js.Any*): js.Array[js.Dynamic]      = js.native

@js.native
trait BbBackgroundArea extends js.Object:
  def schedule(name: String, cron: String, handler: js.Function0[js.Promise[Unit]]): Unit = js.native
  /** service: { start(signal: AbortSignal) }; must resolve once the signal aborts. */
  def service(name: String, service: js.Any): Unit = js.native

@js.native
trait BbCliArea extends js.Object:
  def register(registration: js.Any): Unit = js.native

@js.native
trait BbAgentsArea extends js.Object:
  def registerTool(registration: js.Any): Unit = js.native
  /** Called with { thread, project, environment, host, provider }; returns which of this plugin's { tools, skills } the thread gets, and
    * { instructions }. Synchronous.
    */
  def configure(provider: js.Function1[js.Dynamic, js.Any]): Unit = js.native

@js.native
trait BbStatusArea extends js.Object:
  def needsConfiguration(message: String): Unit = js.native

@js.native
trait BbUiArea extends js.Object:
  /** Blocks until the app submits or cancels the plugin-owned composer form. */
  def requestInput(request: js.Any): js.Promise[js.Dynamic]                  = js.native
  def requestInput(request: js.Any, options: js.Any): js.Promise[js.Dynamic] = js.native

@js.native
trait BbEventsArea extends js.Object:
  /** Thread lifecycle events: thread.created/active/idle/failed/archived/deleted. Additive, observe-only. */
  def on(event: String, handler: js.Function1[js.Dynamic, js.Any]): Unit = js.native

@js.native
trait BbRealtimeArea extends js.Object:
  /** Ephemeral broadcast to every connected client; received by the frontend useRealtime hook. */
  def publish(channel: String, payload: js.Any): Unit = js.native

@js.native
trait BbRpcArea extends js.Object:
  /** contract: method -> { input, output } Standard Schema pairs; handlers: method -> function. */
  def register(contract: js.Any, handlers: js.Any): Unit = js.native
  /** options: { experimental_discoverable?, experimental_description? }. */
  def register(contract: js.Any, handlers: js.Any, options: js.Any): Unit = js.native
  /** Makes every open frontend ask again for what it reads through this plugin's methods. */
  def experimental_invalidateAll(): Unit = js.native

@js.native
trait BbHttpArea extends js.Object:
  /** Exact-match route at /api/v1/plugins/<id>/http/<path>. Handler is a Hono handler returning a Response. */
  def route(method: String, path: String, handler: js.Function1[js.Dynamic, js.Any]): Unit            = js.native
  def route(method: String, path: String, handler: js.Function1[js.Dynamic, js.Any], opts: js.Any): Unit = js.native
  /** The handler returns { onOpen(socket), onMessage(socket, data), onClose(socket), onError }, each optional. */
  def experimental_websocket(path: String, handler: js.Function1[js.Dynamic, js.Any]): Unit = js.native

@js.native
trait BbSdk extends js.Object:
  /** args: { event: "thread:changed", threadId?, callback } and the like; returns the unsubscribe function. */
  def subscribe(args: js.Any): js.Function0[Unit] = js.native
  val threads: BbThreadsArea           = js.native
  val environments: BbEnvironmentsArea = js.native
  val files: BbFilesArea               = js.native
  val projects: BbProjectsArea         = js.native
  val system: BbSystemArea             = js.native
  val hosts: BbHostsArea               = js.native
  val terminals: BbTerminalsArea       = js.native
  val plugins: BbPluginsArea           = js.native

@js.native
trait BbPluginsArea extends js.Object:
  /** args: { pluginId, method, input?, outputSchema }; outputSchema needs only `parse(result)`. */
  def callRpc(args: js.Any): js.Promise[js.Dynamic] = js.native
  /** args: { pluginId?, method? }; the rpc methods registered with experimental_discoverable: true. */
  def experimental_discoverRpc(args: js.Any): js.Promise[js.Array[js.Dynamic]] = js.native

@js.native
trait BbHostsArea extends js.Object:
  def list(args: js.Any): js.Promise[js.Dynamic] = js.native

@js.native
trait BbTerminalsArea extends js.Object:
  def create(args: js.Any): js.Promise[js.Dynamic] = js.native
  def get(args: js.Any): js.Promise[js.Dynamic]    = js.native
  def close(args: js.Any): js.Promise[js.Dynamic]  = js.native

@js.native
trait BbSystemArea extends js.Object:
  /** bb's configuration; `serverAccess.providers` are the ways to reach this server from elsewhere, each with its `availability`. */
  def config(): js.Promise[js.Dynamic] = js.native
  /** args: { file: Blob, prompt?, signal? }; resolves { text }. Files cap at 25 MiB. */
  def transcribeVoice(args: js.Any): js.Promise[js.Dynamic] = js.native

@js.native
trait BbThreadEventsArea extends js.Object:
  /** args: { threadId, afterSeq?, beforeSeq?, limit?, order?, types? }; resolves the event rows. */
  def list(args: js.Any): js.Promise[js.Array[js.Dynamic]] = js.native

@js.native
trait BbThreadsArea extends js.Object:
  val events: BbThreadEventsArea                      = js.native
  def get(args: js.Any): js.Promise[js.Dynamic]       = js.native
  /** args: { projectId?, archived?, includeHidden?, limit?, offset?, ... }; resolves the thread rows. */
  def list(args: js.Any): js.Promise[js.Array[js.Dynamic]] = js.native
  /** args: { threadId, pluginId? }; resolves this plugin's JSON namespace on the thread ({} when absent). */
  def getPluginMetadata(args: js.Any): js.Promise[js.Dynamic]    = js.native
  /** args: { threadId, pluginId?, set?, remove? }; resolves the complete resulting namespace. */
  def updatePluginMetadata(args: js.Any): js.Promise[js.Dynamic] = js.native
  /** args: { threadIds (1–200), pluginId? }; resolves { threads: [{ threadId, metadata }] }, omitting threads without a namespace. */
  def experimental_listPluginMetadata(args: js.Any): js.Promise[js.Dynamic] = js.native
  /** args: { threadIds (1–200) }; resolves { threads: [{ threadId, ancestorIds }] } parent first, archived included. */
  def experimental_listAncestors(args: js.Any): js.Promise[js.Dynamic] = js.native
  def send(args: js.Any): js.Promise[js.Dynamic]      = js.native
  def spawn(args: js.Any): js.Promise[js.Dynamic]     = js.native
  def timeline(args: js.Any): js.Promise[js.Dynamic]  = js.native
  /** args: { threadId }; resolves { output }: the thread's last assistant text, or null. */
  def output(args: js.Any): js.Promise[js.Dynamic]    = js.native
  def storageLocation(args: js.Any): js.Promise[js.Dynamic] = js.native
  def unarchive(args: js.Any): js.Promise[js.Dynamic] = js.native

@js.native
trait BbEnvironmentsArea extends js.Object:
  def get(args: js.Any): js.Promise[js.Dynamic] = js.native
  /** args: { hostId?, path?, projectId?, limit, offset?, ... }; resolves the environment rows. */
  def list(args: js.Any): js.Promise[js.Array[js.Dynamic]] = js.native
  /** args: { environmentId, includeFiles, includeDirectories, folders?, limit? }, all strings; resolves
    * { paths: [{ path, kind: "file" | "directory" }], truncated }, leaving out what git ignores.
    */
  def paths(args: js.Any): js.Promise[js.Dynamic] = js.native

@js.native
trait BbFilesArea extends js.Object:
  def read(args: js.Any): js.Promise[js.Dynamic]  = js.native
  def write(args: js.Any): js.Promise[js.Dynamic] = js.native

@js.native
trait BbProjectsArea extends js.Object:
  def list(args: js.Any): js.Promise[js.Array[js.Dynamic]] = js.native
  def fileContent(args: js.Any): js.Promise[js.Dynamic]     = js.native
