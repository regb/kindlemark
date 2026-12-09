package kindlemark
package core

import scala.collection.mutable

import sgl.engine.gameobject.Color
import sgl.engine.gameobject.render2d.Text2D
import kindlemark.game._
import sgl.ui.{Ink, Surface}

/** Where the plate with the name of a city is. */
final case class Plate(left: Float, top: Float, width: Float, height: Float, k: Float) {
  def contains(x: Float, y: Float): Boolean = x >= left && x < left + width && y >= top && y < top + height
}
object Plate {
  def of(c: City, g: Grid, eye: Eye): Plate = {
    // Far away, names stay readable.
    val k = scala.math.max(1f, 0.82f / eye.pixelsPerUnit)
    val width = Text2D.width(c.name, 17f * k, bold = true) + 60f * k
    Plate(eye.nearX(c.tile) - width / 2f, Geo.y(g, c.tile) - 74f - 14f * (k - 1f), width, 25f * k, k)
  }
}

/** Names and colors of players. */
object Banner {
  private val darkRgb = 0x7a4ab0
  def rgb(v: PlayerView, o: PlayerId): Int = v.nation(o).fold(darkRgb)(_.color)
  private val colors = mutable.HashMap.empty[Int, Color]
  def color(v: PlayerView, o: PlayerId): Color = { val c = rgb(v, o); colors.getOrElseUpdate(c, Color.hex(c)) }
  def emblem(v: PlayerView, o: PlayerId): String = v.nationIndex(o).fold("nestmark")("e_" + _)
  def name(v: PlayerView, o: PlayerId): String = if(o == v.me) "We" else v.nation(o).fold("The dark")(_.name)

  /** A troop for an interface, where it stands in step with a time. */
  def troop(s: Surface, art: Art, kind: TroopKind, rgb: Int, x: Float, y: Float, side: Float, time: Float): Unit = {
    val cast = art.casts.of(kind)
    if(kind.dark) {
      val f = cast.walk((time * 7f).toInt % cast.walk.length).plain
      val k = side / 200f
      val name = s"m_${kind.id}_w${(time * 7f).toInt % cast.walk.length}"
      s.image(name, x + side / 2f + f.x * k, y + side * 0.86f + f.y * k, f.width * k, f.height * k)
    } else {
      val q = side / 88f
      val k = q * Figure.K * (if(cast.craft) 1.05f else 1.12f)
      val tint = Ink.rgb(rgb).mix(Ink.White, 0.18f)
      val pose = kind.body + "_" + kind.arm + (if(cast.craft) "_w" + (time * 2.6f).toInt % cast.walk.length else "_i")
      Places.of(cast.many).zipWithIndex.foreach { case ((dx, dy), i) =>
        val fx = x + side / 2f + dx * q * 1.2f
        val fy = y + side * 0.8f + dy * q * 1.2f
        val breath = if(cast.craft) 1f else 1f + 0.016f * scala.math.sin(time * 2.1f + i * 1.3f).toFloat
        def layer(name: String, color: Ink): Unit = art.frames.get(name).foreach { f =>
          s.image(name, fx + f.x * k, fy + f.y * k * breath, f.width * k, f.height * k * breath, color)
        }
        s.image("soft", fx - 17f * q, fy - 6f * q, 34f * q, 13f * q, Ink.argb(0x99000000))
        layer("c_" + pose, Ink.White)
        layer("t_" + pose, tint)
      }
      if(kind.gear.nonEmpty) s.image("g_" + kind.gear, x - side * 0.02f, y + side * 0.5f, side * 0.4f, side * 0.4f)
    }
  }
}
