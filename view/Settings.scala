package kindlemark
package core

import kindlemark.game.JsonValue

/** Choices that outlive a game. */
final class Settings(services: Services) {
  var sound = 0.8f
  var music = 0.6f
  var scale = 1f
  var quick = false
  var yields = false
  var grid = false
  var guide = true

  services.read("settings").foreach { text =>
    try {
      val v = JsonValue.parse(text)
      sound = v("sound").doubleOr(sound.toDouble).toFloat
      music = v("music").doubleOr(music.toDouble).toFloat
      scale = v("scale").doubleOr(1).toFloat
      quick = v("quick").booleanOr(quick)
      yields = v("yields").booleanOr(yields)
      grid = v("grid").booleanOr(grid)
      guide = v("guide").booleanOr(guide)
    } catch { case _: RuntimeException => () }
  }
  def save(): Unit = services.write("settings", JsonValue.obj(
    "sound" -> JsonValue.Num(sound.toDouble),
    "music" -> JsonValue.Num(music.toDouble),
    "scale" -> JsonValue.Num(scale.toDouble),
    "quick" -> JsonValue.Bool(quick),
    "yields" -> JsonValue.Bool(yields),
    "grid" -> JsonValue.Bool(grid),
    "guide" -> JsonValue.Bool(guide)
  ).write)
}

/** Saved games, by name, the latest first. */
final class Shelf(services: Services) {
  def names: Vector[String] = services.read("games") match {
    case Some(t) => try JsonValue.parse(t).strings catch { case _: RuntimeException => Vector.empty }
    case None => Vector.empty
  }
  def read(name: String): Option[String] = services.read(s"game:$name")
  def write(name: String, text: String): Unit = {
    services.write(s"game:$name", text)
    services.write("games", JsonValue.strings(name +: names.filterNot(_ == name)).write)
  }
  def drop(name: String): Unit = {
    services.write(s"game:$name", "")
    services.write("games", JsonValue.strings(names.filterNot(_ == name)).write)
  }
}

/** A game as it is saved: its state, and what the person had been shown. */
final case class SavedGame(state: String, guide: Int) {
  def write: String = JsonValue.obj("state" -> JsonValue.Str(state), "guide" -> JsonValue.Num(guide.toDouble)).write
}
object SavedGame {
  /** None of what cannot be read. */
  def read(text: String): Option[SavedGame] =
    try { val v = JsonValue.parse(text); Some(SavedGame(v("state").string, v("guide").intOr(0))) }
    catch { case _: RuntimeException => None }
}
