package kindlemark.game

import scala.scalajs.js.annotation.JSExportTopLevel

object Main {
  @JSExportTopLevel("fingerprint")
  def fingerprint(rulesText: String, seed: Int): String = CrossCheck.fingerprint(rulesText, seed)
}
