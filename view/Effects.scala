package kindlemark
package core

import scala.collection.mutable

import sgl.engine.gameobject.Color
import sgl.engine.gameobject.render2d.{Painter2D, Text2D}
import sgl.geometry.Vec2

/** Something that flies about for a moment. */
private final class Mote(
    var x: Float, var y: Float, var vx: Float, var vy: Float, val life: Float, val size: Float, val color: Color,
    val additive: Boolean
) { var age = 0f }

private final class Floater(val x: Float, var y: Float, val text: String, val color: Color) { var age = 0f }

/** An arrow or the like, in the air. */
private final class Shot(
    x0: Float, y0: Float, x1: Float, y1: Float, arm: String, val life: Float
) {
  var age = 0f
  private def high: Float = arm match { case "guns" => 0f; case _ => 34f }
  private def at(t: Float): (Float, Float) =
    (x0 + (x1 - x0) * t, y0 + (y1 - y0) * t - scala.math.sin(t * 3.1416).toFloat * high)
  def draw(p: Painter2D, art: Art, eye: Eye): Unit = {
    val t = scala.math.min(1f, age / life)
    val shift = eye.near(x0) - x0
    val (ax, y) = at(t)
    val (bx, by) = at(scala.math.max(0f, t - 0.05f))
    val l = scala.math.max(0.1f, scala.math.hypot(ax - bx, y - by).toFloat)
    val (dx, dy) = ((ax - bx) / l, (y - by) / l)
    val x = ax + shift
    arm match {
      case "guns" =>
        p.additive {
          for(i <- -1 to 1) p.line(x - dx * 26f, y - dy * 26f + i * 7f, x, y + i * 7f, 2.6f, Color.hex(0xffe0a0, 0.9f))
        }
      case "spit" =>
        p.additive {
          p.sprite(art("soft"), x, y, 42f, 42f, 0f, Color.hex(0x9dff7a, 0.8f))
          p.sprite(art("spark"), x, y, 20f, 20f, 0f, Color.hex(0xe8ffd0))
        }
      case _ =>
        for(i <- -1 to 1) {
          val (qx, qy) = (x + i * 9f, y + i * 6f)
          p.line(qx - dx * 17f, qy - dy * 17f, qx, qy, 2.4f, Color.hex(0xd8c8a0))
          p.line(qx - dx * 17f, qy - dy * 17f, qx - dx * 12f, qy - dy * 12f, 4.4f, Color.hex(0xe8e0d0))
          p.line(qx - dx * 3f, qy - dy * 3f, qx, qy, 4f, Color.hex(0xf4f8ff))
        }
    }
  }
}

/** What is only there to be looked at, and gone in a moment. */
final class Effects {
  val whim = new Whim(77)
  var time = 0f
  var shake = 0f
  private var flash = 0f
  private var flashColor: Color = Color.White
  private val motes = mutable.ArrayBuffer.empty[Mote]
  private val floaters = mutable.ArrayBuffer.empty[Floater]
  private val shots = mutable.ArrayBuffer.empty[Shot]
  private val later = mutable.ArrayBuffer.empty[(Float, () => Unit)]

  /** Does something in a while. */
  def after(seconds: Float)(f: => Unit): Unit = later += ((time + seconds, () => f))
  def quake(by: Float): Unit = shake = scala.math.min(10f, shake + by)
  def flashes(rgb: Int, strength: Float): Unit = { flash = strength; flashColor = Color.hex(rgb) }
  def number(x: Float, y: Float, text: String, rgb: Int): Unit = floaters += new Floater(x, y, text, Color.hex(rgb))
  def shoots(x0: Float, y0: Float, x1: Float, y1: Float, arm: String, life: Float): Unit =
    shots += new Shot(x0, y0, x1, y1, arm, life)

  private def add(m: Mote): Unit = if(motes.size < 1500) motes += m
  def mote(x: Float, y: Float, vx: Float, vy: Float, life: Float, size: Float, rgb: Int, alpha: Float,
      additive: Boolean = true): Unit = add(new Mote(x, y, vx, vy, life, size, Color.hex(rgb, alpha), additive))
  def burst(x: Float, y: Float, n: Int, rgb: Int, speed: Float): Unit = for(_ <- 0 until n) {
    val a = whim.unit() * 6.283
    val v = (0.25f + whim.unit()) * speed
    mote(x, y, scala.math.cos(a).toFloat * v, scala.math.sin(a).toFloat * v * 0.7f - 30f, 0.4f + whim.unit() * 0.7f,
      9f + whim.unit() * 13f, rgb, 0.85f)
  }
  /** It rises, and spreads as it thins. */
  def smoke(x: Float, y: Float, n: Int): Unit = for(_ <- 0 until n)
    mote(x + whim.around(10f), y, whim.unit() * 16f + 4f, -20f - whim.unit() * 16f, 1.6f + whim.unit() * 1.3f,
      20f + whim.unit() * 16f, 0x8a8680, 0.34f, additive = false)
  def dust(x: Float, y: Float): Unit =
    mote(x + whim.around(30f), y - 1f, whim.around(20f), -5f, 0.55f, 13f + whim.unit() * 8f, 0xa89878, 0.2f,
      additive = false)

  def update(dt: Float): Unit = {
    time += dt
    val due = later.filter(_._1 <= time).sortBy(_._1)
    if(due.nonEmpty) {
      later.filterInPlace(_._1 > time)
      due.foreach(_._2())
    }
    shake = scala.math.max(0f, shake - dt * 26f)
    flash = scala.math.max(0f, flash - dt * 0.8f)
    motes.foreach { m =>
      m.age += dt
      m.x += m.vx * dt
      m.y += m.vy * dt
      m.vx *= 1f - dt * 1.6f
      m.vy *= 1f - dt * 1.6f
    }
    motes.filterInPlace(m => m.age < m.life)
    floaters.foreach { f => f.age += dt; f.y -= dt * 34f }
    floaters.filterInPlace(_.age < 1.3f)
    shots.foreach(_.age += dt)
    shots.filterInPlace(s => s.age < s.life)
  }

  def drawShots(p: Painter2D, art: Art, eye: Eye): Unit = shots.foreach(_.draw(p, art, eye))
  def drawMotes(p: Painter2D, art: Art, eye: Eye, shown: (Float, Float) => Boolean): Unit = {
    val spark = art("spark")
    val soft = art("soft")
    motes.foreach { m =>
      val x = eye.near(m.x)
      if(!m.additive && shown(x, m.y)) {
        val k = m.age / m.life
        val size = m.size * (0.7f + 1.6f * k)
        p.sprite(soft, x, m.y, size, size, 0f, m.color.withAlpha(m.color.alpha * (1f - k) * scala.math.min(1f, k * 6f)))
      }
    }
    p.additive {
      motes.foreach { m =>
        val x = eye.near(m.x)
        if(m.additive && shown(x, m.y)) {
          val k = 1f - m.age / m.life
          val size = m.size * (0.4f + 0.6f * k)
          p.sprite(spark, x, m.y, size, size, 0f, m.color.withAlpha(m.color.alpha * k))
        }
      }
    }
  }
  def drawNumbers(p: Painter2D, eye: Eye): Unit = floaters.foreach { f =>
    val a = scala.math.min(1f, (1.3f - f.age) * 2f)
    val size = 25f * scala.math.max(1f, 0.8f / eye.pixelsPerUnit)
    val x = eye.near(f.x) - Text2D.width(f.text, size, bold = true) / 2f
    p.text(f.text, Vec2(x + 1.5f, f.y + 1.5f), size, Color(0f, 0f, 0f, a * 0.8f), bold = true)
    p.text(f.text, Vec2(x, f.y), size, f.color.withAlpha(a), bold = true)
  }
  def drawFlash(p: Painter2D, x0: Float, y0: Float, x1: Float, y1: Float): Unit =
    if(flash > 0f) p.rect(x0, y0, x1 - x0, y1 - y0, flashColor.withAlpha(flash * 0.4f))
}
