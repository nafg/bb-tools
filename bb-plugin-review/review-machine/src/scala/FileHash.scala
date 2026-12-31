package review

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

@js.native
@JSImport("node:crypto", JSImport.Namespace)
private object Crypto extends js.Object:
  def createHash(algorithm: String): js.Dynamic = js.native

object FileHash:
  def of(content: js.Dynamic): String = Crypto.createHash("sha256").update(content).digest("hex").asInstanceOf[String]

  /** The files at any depth in a folder, by their paths in it. */
  def filesIn(root: String): Vector[String] =
    Fs.readdirSync(root, js.Dynamic.literal("recursive" -> true)).toVector.filter(path => Fs.statSync(s"$root/$path").isFile().asInstanceOf[Boolean])
