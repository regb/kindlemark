package kindlemark
package core

import sgl.engine.gameobject.{Color, Scope}
import sgl.engine.gameobject.render2d.{Baked2D, Painter2D}
import sgl.engine.gameobject.render3d.Renderer
import kindlemark.game._

/** The land and what stands on it, baked in chunks.
  *
  * Each layer tells what it draws of a tile with a number, so that a chunk is
  * drawn again when, and only when, what it would draw has changed. Nobody has
  * to say so, or could forget to.
  */
final class MapView(g: Grid, art: Art, renderer: Renderer, settings: Settings, first: PlayerView)(using Scope) {
  import Geo.S

  private var v: PlayerView = first
  private val Chunk = 8
  private val columns = (g.width + Chunk - 1) / Chunk
  private val rows = (g.height + Chunk - 1) / Chunk
  private def tiles(i: Int): Iterator[Tile] = {
    val (cx, cy) = (i % columns, i / columns)
    for {
      y <- (cy * Chunk until scala.math.min(g.height, (cy + 1) * Chunk)).iterator
      x <- (cx * Chunk until scala.math.min(g.width, (cx + 1) * Chunk)).iterator
      t <- g.at(x, y)
    } yield t
  }

  private final class Layer(of: Tile => Int)(paint: (Painter2D, Tile) => Unit) {
    private val marks = new Array[Int](columns * rows)
    private def mark(i: Int): Int = tiles(i).foldLeft(17)((h, t) => h * 31 + of(t))
    val baked: Array[Baked2D] = Array.tabulate(columns * rows) { i =>
      marks(i) = mark(i)
      renderer.bake2D(p => tiles(i).foreach(paint(p, _)))
    }
    def refresh(): Unit = baked.indices.foreach { i =>
      val now = mark(i)
      if(now != marks(i)) {
        marks(i) = now
        baked(i).invalidate()
      }
    }
  }

  private val grounds = v.rules.terrains.map { t =>
    t.id -> (if(t.blocked) art.series("torbase") else art.series(t.id))
  }.toMap
  private val covers = v.rules.covers.map(c => c.id -> art.series(c.id)).toMap
  private val towns = Array.tabulate(4)(i => art("hold" + (i + 1)))
  private val (fog, soft, hexfill, hexring) = (art("fog"), art("soft"), art("hexfill"), art("hexring"))
  private def pick(t: Tile): Int = java.lang.Math.floorMod((t * 7919) ^ (t >> 3), 3)
  private def isWater(t: Tile): Boolean = v.terrain(t).exists(_.water)
  private def bit(b: Boolean, i: Int): Int = if(b) 1 << i else 0

  private val water = new Layer(t => bit(v.knows(t), 0))({ (p, t) =>
    v.terrain(t).filter(_.water).foreach(x => p.sprite(grounds(x.id)(pick(t)), Geo.x(g, t), Geo.y(g, t), S, S))
  })
  private val land = new Layer(t => bit(v.knows(t), 0))({ (p, t) =>
    v.terrain(t).filterNot(_.water).foreach { x =>
      val (cx, cy) = (Geo.x(g, t), Geo.y(g, t))
      // Where land meets water there is a shore.
      for(d <- 0 until 6; n <- g.side(t, d) if isWater(n)) edge(p, cx, cy, d, Geo.R * 1.06f, 13f, Color.hex(0xcfe4dc, 0.16f))
      p.sprite(grounds(x.id)(pick(t)), cx, cy, S, S)
    }
  })
  private def edge(p: Painter2D, cx: Float, cy: Float, d: Int, r: Float, width: Float, color: Color): Unit =
    p.line(cx + Geo.cornerX(d, r), cy + Geo.cornerY(d, r), cx + Geo.cornerX(d + 1, r), cy + Geo.cornerY(d + 1, r),
      width, color)

  // Glints on water, which move by the effect they are drawn through.
  private val glints = new Layer(t => bit(v.sees(t), 0) | bit(v.knows(t), 1))({ (p, t) =>
    if(v.sees(t)) v.terrain(t).filter(_.water).foreach { x =>
      p.sprite(fog, Geo.x(g, t), Geo.y(g, t), S, S, 0f, Color(1f, 1f, 1f, if(x.deep) 0.10f else 0.17f))
    }
  })
  private val shimmer = renderer.createEffect2D("""
    float ripple(vec2 p, float t) {
      return sin(p.x * 0.043 + t * 0.9 + sin(p.y * 0.031 + t * 0.6) * 1.6)
        + sin(p.y * 0.058 - t * 0.7 + sin(p.x * 0.029 - t * 0.4) * 1.8);
    }
    vec4 effect(vec4 color, vec2 uv, vec2 position, vec4 params) {
      float k = ripple(position, params.x) * 0.5 + ripple(position * 2.1 + 70.0, params.x * 1.4) * 0.3;
      float crest = smoothstep(0.70, 1.0, 1.0 - abs(k));
      return vec4(0.72, 0.90, 1.0, color.a * crest);
    }
  """)

  private def owner(t: Tile): Int = v.ownerAt(t).fold(-1)(o => o: Int)
  private val marks = new Layer(t => (owner(t) + 1) * 8 + bit(settings.grid, 0) + bit(v.knows(t), 1))({ (p, t) =>
    if(v.knows(t)) {
      val (cx, cy) = (Geo.x(g, t), Geo.y(g, t))
      v.ownerAt(t).foreach { o =>
        val c = Banner.color(v, o)
        p.sprite(hexfill, cx, cy, S, S, 0f, c.withAlpha(0.07f))
        for(d <- 0 until 6 if !g.side(t, d).exists(n => v.ownerAt(n).contains(o))) {
          edge(p, cx, cy, d, Geo.R - 2f, 4f, c)
          edge(p, cx, cy, d, Geo.R - 7f, 7f, c.withAlpha(0.35f))
          edge(p, cx, cy, d, Geo.R - 13f, 7f, c.withAlpha(0.14f))
        }
      }
      if(settings.grid) p.sprite(hexring, cx, cy, S, S, 0f, Color(1f, 1f, 1f, 0.10f))
    }
  })

  private def townSize(c: City): Int = scala.math.min(3, (c.population - 1) / 3)
  private def thing(t: Tile): Int =
    if(!v.knows(t)) 0
    else {
      val y = if(settings.yields && v.sees(t)) v.yields(t).hashCode else 0
      (v.cityAt(t).fold(9)(townSize) * 31 + v.improvement(t).fold(0)(_.id.hashCode)) * 31 + y * 2 + 1
    }
  private val things = new Layer(thing)({ (p, t) =>
    if(v.knows(t)) {
      val (cx, cy) = (Geo.x(g, t), Geo.y(g, t))
      if(v.terrain(t).exists(_.blocked)) p.sprite(art("tor" + pick(t)), cx, cy - 10f, S, S)
      v.cityAt(t) match {
        case Some(c) => p.sprite(towns(townSize(c)), cx, cy - 8f, S * 1.02f, S * 1.02f)
        case None =>
          val dim = if(v.improvement(t).nonEmpty) 0.85f else 1f
          v.cover(t).foreach(c => p.sprite(covers(c.id)(pick(t)), cx, cy, S, S, 0f, Color(1f, 1f, 1f, dim)))
          v.improvement(t).foreach(i => p.sprite(art("r_" + i.id), cx, cy - 4f, S * 0.86f, S * 0.86f))
          v.resource(t).foreach(r => p.sprite(art("f_" + r.id), cx - 27f, cy + 21f, 27f, 27f))
      }
      if(settings.yields && v.sees(t) && v.cityAt(t).isEmpty) {
        val shown = Describe.parts(v.yields(t)).filter(_._2 > 0)
        shown.zipWithIndex.foreach { case ((icon, n), i) =>
          val x = cx + (i - (shown.size - 1) / 2f) * 22f
          p.sprite(art(icon), x, cy + 30f, 18f, 18f)
          if(n > 1) p.text(n.toString, sgl.geometry.Vec2(x + 3f, cy + 30f), 14f, Color.White, bold = true)
        }
      }
    }
  })

  // The dark, over it all: what is not known, not seen, or not lit.
  private val shade = new Layer(t => bit(v.knows(t), 0) | bit(v.sees(t), 1) | bit(v.isLit(t), 2))({ (p, t) =>
    val (cx, cy) = (Geo.x(g, t), Geo.y(g, t))
    if(!v.knows(t)) p.sprite(fog, cx, cy, S * 1.12f, S * 1.12f, 0f, Color.hex(0x06080f))
    else if(!v.sees(t)) p.sprite(fog, cx, cy, S, S, 0f, Color.hex(0x060912, 0.74f))
    else if(!v.isLit(t)) p.sprite(fog, cx, cy, S, S, 0f, Color.hex(0x0a0c22, 0.36f))
  })
  private val warm = new Layer(t => bit(v.sees(t), 0) | bit(v.isLit(t), 1))({ (p, t) =>
    if(v.sees(t) && v.isLit(t))
      p.sprite(soft, Geo.x(g, t), Geo.y(g, t), S * 1.5f, S * 1.5f, 0f, Color.hex(0xff9a38, 0.075f))
  })
  private val layers = Vector(water, land, glints, marks, things, shade, warm)

  /** A small picture of the whole world, a point or so for each tile. */
  val minimap: Baked2D = renderer.bake2D { p =>
    g.tiles.foreach { t =>
      v.terrain(t).foreach { x =>
        val base = Color.hex(MapView.palette.getOrElse(x.id, 0x55555f))
        val c = v.ownerAt(t).fold(base)(o => Tint.mix(base, Banner.color(v, o), 0.62f))
        val shown = if(!v.sees(t)) Tint.mix(c, Tint.Dark, 0.45f) else Tint.mix(c, Color.White,
            if(v.isLit(t)) 0.12f else 0f)
        p.rect(g.x(t) + (g.y(t) & 1) * 0.5f, g.y(t).toFloat, 1.05f, 1.05f, shown)
      }
    }
    (v.myCities ++ v.citiesKnown).foreach { c =>
      p.rect(g.x(c.tile) + (g.y(c.tile) & 1) * 0.5f - 0.4f, g.y(c.tile) - 0.4f, 1.9f, 1.9f, Color.White)
    }
  }

  /** Shows another moment of the game. */
  def show(next: PlayerView): Unit = {
    v = next
    layers.foreach(_.refresh())
    minimap.invalidate()
  }

  /** Draws what lies in a rectangle of the world, as often as it goes around in it. */
  private def each(layer: Layer, p: Painter2D, x0: Float, y0: Float, x1: Float, y1: Float): Unit = {
    val width = Geo.width(g)
    val (cw, ch) = (Chunk * Geo.W, Chunk * Geo.R * 1.5f)
    for {
      turn <- scala.math.floor((x0 - 100) / width).toInt to scala.math.floor((x1 + 100) / width).toInt
      cy <- scala.math.max(0, scala.math.floor((y0 - 100) / ch).toInt) until rows if cy * ch < y1 + 100
      cx <- 0 until columns if cx * cw + turn * width < x1 + 100 && (cx + 1) * cw + turn * width > x0 - 100
    } p.baked(layer.baked(cy * columns + cx), turn * width, 0f)
  }
  def drawLand(p: Painter2D, x0: Float, y0: Float, x1: Float, y1: Float, time: Float): Unit = {
    each(water, p, x0, y0, x1, y1)
    p.effect(shimmer, time)(each(glints, p, x0, y0, x1, y1))
    Vector(land, marks, things).foreach(each(_, p, x0, y0, x1, y1))
  }
  def drawShade(p: Painter2D, x0: Float, y0: Float, x1: Float, y1: Float): Unit = {
    each(shade, p, x0, y0, x1, y1)
    p.additive(each(warm, p, x0, y0, x1, y1))
  }
}
object MapView {
  private val palette = Map("deep" -> 0x0c1a2e, "shelf" -> 0x1d4258, "moss" -> 0x3f6038, "gravel" -> 0x746a56,
    "peat" -> 0x3a3226, "cinder" -> 0x54382f, "frost" -> 0xb0bec9)
}
