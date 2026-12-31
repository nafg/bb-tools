package review

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

@js.native
@JSImport("node:child_process", JSImport.Namespace)
object ChildProcess extends js.Object:
  def spawn(file: String, args: js.Array[String], options: js.Any): Child = js.native

@js.native
trait Emitter extends js.Object:
  def on(event: String, listener: js.Function1[js.Dynamic, Unit]): Unit = js.native

@js.native
trait NodeStream extends Emitter:
  def setEncoding(name: String): Unit = js.native
  def end(text: String): Unit         = js.native

@js.native
trait Child extends Emitter:
  val stdin: NodeStream          = js.native
  val stdout: NodeStream         = js.native
  val stderr: NodeStream         = js.native
  def kill(signal: String): Unit = js.native

@js.native
@JSImport("node:fs", JSImport.Namespace)
object Fs extends js.Object:
  def existsSync(path: String): Boolean                     = js.native
  def readFileSync(path: String, encoding: String): String  = js.native
  def readFileSync(path: String): js.Dynamic                = js.native
  def readdirSync(path: String, options: js.Any): js.Array[String] = js.native
  def statSync(path: String): js.Dynamic                    = js.native
  def writeFileSync(path: String, content: js.Dynamic): Unit = js.native
  def writeFileSync(path: String, text: String): Unit       = js.native
  def mkdirSync(path: String, options: js.Any): Unit        = js.native
  def symlinkSync(target: String, path: String): Unit       = js.native
  def mkdtempSync(prefix: String): String                   = js.native
  def rmSync(path: String, options: js.Any): Unit           = js.native

@js.native
@JSImport("node:os", JSImport.Namespace)
object Os extends js.Object:
  def tmpdir(): String  = js.native
  def homedir(): String = js.native

@js.native
@JSImport("node:buffer", "Buffer")
object Buffer extends js.Object:
  def concat(parts: js.Array[js.Dynamic]): js.Dynamic      = js.native
  def from(text: String, encoding: String): js.Dynamic     = js.native

@js.native
@JSImport("node:zlib", JSImport.Namespace)
object Zlib extends js.Object:
  def gzipSync(content: js.Dynamic): js.Dynamic   = js.native
  def gunzipSync(content: js.Dynamic): js.Dynamic = js.native
