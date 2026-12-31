package converseapp

import scala.scalajs.js

object Platform:
  /** The page runs on Android. */
  val isAndroid: Boolean = js.Dynamic.global.navigator.userAgent.asInstanceOf[String].contains("Android")

  /** The browser's own speech, which Android's WebView (bb's Android app) does
    * not have. Only `js.typeOf` may ask about a global that may not exist:
    * reading it any other way, `js.isUndefined` included, throws.
    */
  def speechSynthesis: Option[js.Dynamic] =
    if js.typeOf(js.Dynamic.global.speechSynthesis) == "undefined" then None
    else Some(js.Dynamic.global.speechSynthesis)
