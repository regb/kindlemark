package kindlemark
package core

import sgl.engine.gameobject.Color
import sgl.engine.gameobject.render2d.CameraRig2D
import kindlemark.game.{Grid, Tile}
import sgl.geometry.Vec2

/** Where tiles are in the world, and which one is where. */
object Geo {
  /** From the center of a hexagon to its corners, in world units. */
  val R = 52f
  val W: Float = R * 1.7320508f
  /** How large pictures of tiles are drawn. */
  val S = 160f
  def x(g: Grid, t: Tile): Float = (g.x(t) + (g.y(t) & 1) * 0.5f) * W
  def y(g: Grid, t: Tile): Float = g.y(t) * R * 1.5f
  def width(g: Grid): Float = g.width * W
  def height(g: Grid): Float = g.height * R * 1.5f

  def tile(g: Grid, px: Float, py: Float): Option[Tile] = {
    val row = scala.math.round(py / (R * 1.5f))
    var best: Option[Tile] = None
    var least = R * R * 1.2f
    for(r <- row - 1 to row + 1) {
      val c = scala.math.round(px / W - (r & 1) * 0.5f)
      for(k <- c - 1 to c + 1) {
        val dx = px - (k + (r & 1) * 0.5f) * W
        val dy = py - r * R * 1.5f
        val d = dx * dx + dy * dy
        if(d < least) g.at(k, r).foreach { t => least = d; best = Some(t) }
      }
    }
    best
  }
  // The corners, from the center. Side d goes from corner d to the next one.
  private val cos = Array.tabulate(7)(i => scala.math.cos(-scala.math.Pi / 6 + i * scala.math.Pi / 3).toFloat)
  private val sin = Array.tabulate(7)(i => scala.math.sin(-scala.math.Pi / 6 + i * scala.math.Pi / 3).toFloat)
  def cornerX(i: Int, r: Float): Float = cos(i % 6) * r
  def cornerY(i: Int, r: Float): Float = sin(i % 6) * r
}

object Tint {
  def mix(a: Color, b: Color, t: Float): Color = Color(a.red + (b.red - a.red) * t,
    a.green + (b.green - a.green) * t, a.blue + (b.blue - a.blue) * t, a.alpha + (b.alpha - a.alpha) * t)
  val Dark: Color = Color.hex(0x070912)
}

/** Chance that decides nothing: only for looks. */
final class Whim(start: Int) {
  private var state = start
  def unit(): Float = {
    state ^= state << 13
    state ^= state >>> 17
    state ^= state << 5
    (state & 0xffffff) / 16777216f
  }
  /** Between minus and plus a half of it. */
  def around(spread: Float): Float = (unit() - 0.5f) * spread
  def chance(p: Float): Boolean = unit() < p
  def pick[A](all: Vector[A]): A = all((unit() * all.size).toInt)
}

/** Where one looks: the camera of the map, which goes around from east to west. */
final class Eye(g: Grid, rig: CameraRig2D) {
  rig.minZoom = 0.3f
  rig.maxZoom = 2f
  // Over the land, and a little past its northern and southern edges.
  rig.boundsMin = Vec2(Float.NegativeInfinity, -160f)
  rig.boundsMax = Vec2(Float.PositiveInfinity, Geo.height(g) + 100f)
  rig.zoomTo(0.9f)
  rig.jump()

  def x: Float = rig.position.x
  def y: Float = rig.position.y
  /** How many pixels of the screen a unit of the world takes, now. */
  def pixelsPerUnit: Float = rig.pixelsPerUnit
  /** The size of what one sees, in the world. */
  def view: Vec2 = rig.view

  /** Glides there, by the short way around the world. */
  def lookAt(t: Tile): Unit = rig.lookAt(Vec2(nearX(t), Geo.y(g, t)))
  /** Is there at once. */
  def jump(): Unit = rig.jump()
  def zoomTo(z: Float): Unit = rig.zoomTo(z)
  def worldX(px: Float): Float = rig.screenToWorld(Vec2(px, 0f)).x
  def worldY(py: Float): Float = rig.screenToWorld(Vec2(0f, py)).y
  def toScreenX(wx: Float): Float = rig.worldToScreen(Vec2(wx, 0f)).x
  def toScreenY(wy: Float): Float = rig.worldToScreen(Vec2(0f, wy)).y

  /** The closest to where one looks of where something is, as the world goes around. */
  def near(wx: Float): Float = {
    val width = Geo.width(g)
    wx + scala.math.round((x - wx) / width) * width
  }
  def nearX(t: Tile): Float = near(Geo.x(g, t))

  def drag(dx: Float, dy: Float): Unit = rig.drag(Vec2(dx, dy))
  def pan(dx: Float, dy: Float): Unit = rig.pan(Vec2(dx, dy))
  /** What is under a point stays there. */
  def zoomBy(by: Float, px: Float, py: Float): Unit = rig.zoomAbout(by, Vec2(px, py))
  /** Shakes the camera by that much, without moving where one looks. */
  def shake(dx: Float, dy: Float): Unit = rig.offset = Vec2(dx, dy)

  /** Before the engine moves the camera, where one goes stays on the first copy of the world. */
  def update(): Unit = {
    val around = Geo.width(g)
    if(rig.goal.x < 0f) rig.shift(Vec2(around, 0f))
    if(rig.goal.x >= around) rig.shift(Vec2(-around, 0f))
  }
}
