package kindlemark
package core

import sgl.engine.gameobject._
import sgl.engine.gameobject.render2d._
import kindlemark.game._
import sgl.geometry.Vec2

/** The interface. All of it is in its layers: what is drawn in any other way would be over everything. */
object InterfaceRenderSystem extends GameSystem {
  override val id: SystemId = SystemId("kindlemark.interface")
  override def run(context: GameContext)(using Scope): Unit = {
    val play = context.global[Play]
    context.global[Render2D].screen(0)(p => play.surface.paint(p)(play.ui.draw()))
  }
}

/** The world, from the land up to what flies over it. */
object WorldRenderSystem extends GameSystem {
  override val id: SystemId = SystemId("kindlemark.world")
  override def run(context: GameContext)(using Scope): Unit = {
    val play = context.global[Play]
    val dt = context.dt
    context.global[Render2D].world(0f)(p => new WorldPainter(play, p, dt).draw())
  }
}

private final class WorldPainter(play: Play, p: Painter2D, dt: Float) {
  private val v = play.v
  private val g = play.g
  private val art = play.art
  private val eye = play.eye
  private val time = play.time
  private val x0 = p.camera.x - p.viewport.x / 2f
  private val x1 = p.camera.x + p.viewport.x / 2f
  private val y0 = p.camera.y - p.viewport.y / 2f
  private val y1 = p.camera.y + p.viewport.y / 2f
  private def shown(x: Float, y: Float): Boolean = x > x0 - 100f && x < x1 + 100f && y > y0 - 100f && y < y1 + 100f
  private def x(t: Tile): Float = eye.nearX(t)
  private def y(t: Tile): Float = Geo.y(g, t)
  private def wave(speed: Float, phase: Float = 0f): Float = scala.math.sin(time * speed + phase).toFloat
  private val cities: Vector[City] = (v.myCities ++ v.citiesKnown).filter(c => shown(x(c.tile), y(c.tile)))
  // Tiles that can be seen, and have something on them that moves.
  private val lively: Vector[(Tile, Improvement)] =
    g.tiles.filter(t => v.sees(t) && shown(x(t), y(t))).flatMap(t => v.improvement(t).map(t -> _)).toVector

  def draw(): Unit = {
    play.map.drawLand(p, x0, y0, x1, y1, time)
    plans()
    play.map.drawShade(p, x0, y0, x1, y1)
    // Night falls on the land, not on the lights.
    if(v.isNight) p.rect(x0, y0, x1 - x0, y1 - y0, Color.hex(0x0a0420, 0.34f))
    ambience()
    lights()
    fires()
    marks()
    val figures = play.figures.inOrder.filter(f => shown(f.x, f.y))
    figures.filterNot(_.gone).foreach(under)
    figures.foreach(figure)
    play.effects.drawShots(p, art, eye)
    play.effects.drawMotes(p, art, eye, shown)
    cities.foreach(plate)
    forecast()
    play.effects.drawNumbers(p, eye)
    if(v.isNight) mist()
    pointer()
    play.effects.drawFlash(p, x0, y0, x1, y1)
  }

  // ------------------------------------------------------------- the land

  private def hex(t: Tile, name: String, c: Color, size: Float = Geo.S): Unit = p.sprite(art(name), x(t), y(t), size,
      size, 0f, c)

  /** What is worked by a city that is open, where cities could be, and what is under the pointer. */
  private def plans(): Unit = {
    play.screen.collect { case Screen.City(id) => id }.flatMap(v.city).filter(_.owner == v.me).foreach { c =>
      v.account(c).worked.foreach { t =>
        hex(t, "hexfill", Color.hex(0xffd98a, 0.16f), 152f)
        hex(t, "hexring", Color.hex(0xffd98a, 0.8f))
      }
    }
    play.hover.foreach(hex(_, "hexring", Color(1f, 1f, 1f, 0.5f)))
  }

  /** What the one who is chosen could do. It shines in the dark, too. */
  private def marks(): Unit = {
    play.choice.foreach { c =>
      c.sites.foreach { t =>
        val pulse = 0.55f + 0.3f * wave(3f)
        hex(t, "hexring", Color.hex(0x8fe0a0, pulse))
        p.sprite(art("foundicon"), x(t), y(t) - 4f, 46f, 46f, 0f, Color(1f, 1f, 1f, pulse + 0.15f))
      }
      c.reach.foreach(t => if(t != c.troop.tile) hex(t, "hexfill", Color.hex(0x9fd8ff, 0.08f), 152f))
      for(t <- c.reach; d <- 0 until 6 if !g.side(t, d).exists(n => c.reach(n) || n == c.troop.tile)) {
        val r = Geo.R - 3f
        p.line(x(t) + Geo.cornerX(d, r), y(t) + Geo.cornerY(d, r), x(t) + Geo.cornerX(d + 1, r),
          y(t) + Geo.cornerY(d + 1, r), 3f, Color.hex(0x9fd8ff, 0.75f))
      }
      c.targets.keysIterator.foreach { t =>
        hex(t, "hexfill", Color.hex(0xff5040, 0.24f), 152f)
        hex(t, "hexring", Color.hex(0xff6a50, 0.9f))
      }
      hex(c.troop.tile, "hexring", Color.hex(0xffe08a, 0.65f + 0.35f * wave(4f)), 162f)
    }
    play.mine.flatMap(t => t.order.collect { case Order.Goto(to) => to }).foreach { t =>
      p.sprite(art("flagicon"), x(t), y(t) - 10f, 40f, 40f, 0f, Color(1f, 1f, 1f, 0.8f))
    }
    play.aim.foreach(a => play.choice.foreach(c => way(c.troop, a.path)))
  }
  /** A way, and after how many turns one gets how far on it. */
  private def way(t: Troop, path: Vector[Tile]): Unit = {
    var before = t.tile
    var left = t.moves
    var turns = 0
    path.foreach { n =>
      if(left <= 0) {
        turns += 1
        left = v.kind(t).moves
      }
      left -= v.stepCost(n)
      val ax = x(before)
      val bx = x(n) + scala.math.round((ax - x(n)) / Geo.width(g)) * Geo.width(g)
      p.line(ax, y(before), bx, y(n), 6f, Color.hex(if(turns == 0) 0xffe08a else 0xb0a080, 0.75f))
      if(left <= 0 && n != path.last || n == path.last && turns > 0) {
        p.sprite(art("disc"), bx, y(n), 30f, 30f, 0f, Color.hex(0x2a2218, 0.95f))
        p.text((turns + 1).toString, Vec2(bx - 5f, y(n) - 12f), 19f, Color.hex(0xffe08a), bold = true)
      }
      before = n
    }
  }

  // --------------------------------------------------------- lights, fires

  private def lights(): Unit = p.additive {
    val soft = art("soft")
    cities.filter(c => v.sees(c.tile)).foreach { c =>
      val f = 1f + 0.06f * wave(7f, c.id * 1.7f) + 0.04f * wave(13f, c.id.toFloat)
      val size = (190f + 110f * v.lampRadius(c)) * f
      p.sprite(soft, x(c.tile), y(c.tile) - 30f, size, size, 0f, Color.hex(0xff9a40, if(v.isNight) 0.36f else 0.18f))
      p.sprite(soft, x(c.tile), y(c.tile) - 46f, 52f * f, 52f * f, 0f, Color.hex(0xffd890, 0.38f))
    }
    lively.foreach { case (t, i) =>
      val f = 1f + 0.07f * wave(6f, (t: Int).toFloat)
      if(i.light > 0) p.sprite(soft, x(t), y(t) - 34f, 150f * f, 150f * f, 0f,
          Color.hex(0xffa040, if(v.isNight) 0.4f else 0.2f))
    }
  }
  private def fire(fx: Float, fy: Float, size: Float, seed: Int): Unit = {
    val n = (((time * 11f + seed * 1.7f) % 6f) + 6f).toInt % 6
    p.sprite(art("fire" + n), fx, fy - size * 0.62f, size * (1f + 0.08f * wave(5f, seed.toFloat)), size * 1.5f)
  }
  private def fires(): Unit = {
    cities.filter(c => v.sees(c.tile)).foreach { c =>
      val n = 1 + scala.math.min(3, (c.population - 1) / 3)
      val top = (-(((0.58f + n * 0.12f) * 0.814f - 0.3f) * 78f) + 4f) * 1.02f
      fire(x(c.tile), y(c.tile) - 8f + top, 18f + v.lampRadius(c) * 3f, c.id)
    }
    lively.foreach { case (t, i) => if(i.light > 0) fire(x(t), y(t) - 33f, 26f, t) }
    if(!v.isNight) birds()
  }
  private def birds(): Unit = for(flock <- 0 until 3) {
    val wide = p.viewport.x + 900f
    val fx = p.camera.x - wide / 2f + ((time * (38f + flock * 9f) + flock * 1777f) % wide)
    val fy = p.camera.y - p.viewport.y * 0.32f + flock * p.viewport.y * 0.3f + 40f * wave(0.21f, flock.toFloat)
    for(i <- 0 until 5) {
      val bx = fx - scala.math.abs(i - 2) * 17f
      val by = fy + (i - 2) * 13f
      val flap = wave(8f, i * 1.3f + flock) * 4.5f
      p.line(bx, by, bx - 8f, by - 4f + flap, 2f, Color(0.06f, 0.07f, 0.1f, 0.55f))
      p.line(bx, by, bx + 8f, by - 4f + flap, 2f, Color(0.06f, 0.07f, 0.1f, 0.55f))
    }
  }
  private def mist(): Unit = for(i <- 0 until 14) {
    val sx = x0 + (((i * 377.7f + time * (14f + i)) % (x1 - x0 + 1400f)) - 700f)
    val sy = y0 + ((i * 521.3f) % (y1 - y0 + 1f))
    p.sprite(art("mist"), sx, sy, 1400f, 700f, 0f, Color.hex(0x6a4aa0, 0.07f))
  }

  /** What goes on whether anyone does anything or not. */
  private def ambience(): Unit = {
    val fx = play.effects
    val w = fx.whim
    if(w.chance(dt * 34f)) {
      val mx = p.camera.x + w.around(p.viewport.x)
      val my = p.camera.y + w.around(p.viewport.y)
      val wide = Geo.width(g)
      Geo.tile(g, ((mx % wide) + wide) % wide, my).filter(v.sees).foreach { t =>
        v.terrain(t).map(_.id).foreach {
          case _ if v.cover(t).exists(_.id == "glowcap") => fx.mote(mx, my, w.around(12f), -13f, 2.4f, 7f, 0x70ffe0,
              0.8f)
          case "frost" => fx.mote(mx, my - 30f, w.around(20f) - 12f, 34f, 1.7f, 6f, 0xf0f8ff, 0.85f)
          case "cinder" => fx.mote(mx, my, w.around(16f), -20f, 1.5f, 6f, 0xff7a3a, 0.7f)
          case "moss" if v.isLit(t) && w.chance(0.3f) => fx.mote(mx, my, w.around(24f), -4f, 2.6f, 6f, 0xfff0a0, 0.6f)
          case "peat" if w.chance(0.3f) => fx.mote(mx, my, 8f, -6f, 2.8f, 46f, 0x9aa890, 0.1f, additive = false)
          case _ => ()
        }
      }
    }
    // Chimneys, and embers.
    val lit = cities.filter(c => v.sees(c.tile))
    if(lit.nonEmpty && w.chance(dt * 12f)) {
      val c = w.pick(lit)
      fx.smoke(Geo.x(g, c.tile) + w.around(60f), y(c.tile) - 12f + w.around(30f), 1)
    }
    if(lit.nonEmpty && w.chance(dt * 14f)) {
      val c = w.pick(lit)
      fx.mote(Geo.x(g, c.tile) + w.around(16f), y(c.tile) - 36f, w.around(16f), -32f - w.unit() * 26f, 1.4f + w.unit(),
        5f + w.unit() * 4f, 0xffb04a, 0.8f)
    }
    lively.foreach { case (t, i) => if(i.id == "burner" && w.chance(dt * 1.5f)) fx.smoke(Geo.x(g, t), y(t) - 26f, 1) }
  }

  // ----------------------------------------------------------------- troops

  private def chosen(f: Figure): Boolean = play.troop.exists(_.id == f.troop.id)
  /** Whose they are, at a glance. */
  private def under(f: Figure): Unit = {
    val pulse = if(chosen(f)) 1f + 0.05f * wave(4f) else 1f
    val c = if(chosen(f)) Color.hex(0xffe08a) else Banner.color(v, f.troop.owner).withAlpha(0.95f * f.shown)
    p.sprite(art("soft"), f.x, f.y + 2f, 88f, 40f, 0f, Color(0f, 0f, 0f, 0.5f * f.shown))
    p.sprite(art("ring"), f.x, f.y + 1f, 62f * pulse, 27f * pulse, 0f, c)
  }
  private def figure(f: Figure): Unit = {
    val t = f.troop
    val color = Banner.color(v, t.owner)
    val done = t.owner == v.me && t.moves <= 0 && !play.isBusy && !f.walking && f.blow < 0f
    if(!f.gone) {
      if(f.kind.light > 0) p.additive {
        p.sprite(art("soft"), f.x - 12f, f.y - 32f, 100f, 100f, 0f,
            Color.hex(0xffa040, 0.26f + 0.03f * wave(9f, (t.id: Int).toFloat)))
      }
      if(!f.kind.dark) banner(f, color)
    }
    f.draw(p, art, time, color, if(done) 0.72f else 1f)
    if(!f.gone) {
      if(f.health < 99.5f) {
        val k = scala.math.max(0f, f.health) / 100f
        p.rect(f.x - 22f, f.y + 10f, 44f, 6f, Color(0f, 0f, 0f, 0.8f))
        p.rect(f.x - 21f, f.y + 11f, 42f * k, 4f, if(k > 0.6f) Color.hex(0x7fd06a) else if(k > 0.3f) Color.hex(0xe8c04a) else Color.hex(0xe0503c))
      }
      if(t.owner == v.me) {
        val mark = t.order match {
          case Some(Order.Fortified) => Some("holdicon")
          case Some(Order.Asleep) => Some("sleep")
          case Some(_: Order.Improving) => Some("raiseicon")
          case Some(_: Order.Goto) => Some("arrow")
          case None => if(t.auto) Some("gear") else None
        }
        mark.foreach(m => p.sprite(art(m), f.x - 25f, f.y + 1f, 18f, 18f))
        // Those who wait for orders are easy to find.
        if(t.moves > 0 && t.order.isEmpty && !t.auto && !play.isBusy && v.isActive)
          p.sprite(art("disc"), f.x - 25f, f.y - 2f + 2f * wave(4f, (t.id: Int).toFloat), 11f, 11f, 0f, Color.hex(0xffe08a))
      }
    }
  }
  /** Their banner, which the wind moves. */
  private def banner(f: Figure, color: Color): Unit = {
    val w = wave(3.1f, (f.troop.id: Int).toFloat)
    p.line(f.x + 22f, f.y - 4f, f.x + 22f, f.y - 62f, 2.4f, Color.hex(0x2a1e14, f.shown))
    val cloth = Tint.mix(color, Tint.Dark, 0.5f).withAlpha(f.shown)
    p.sprite(art("banner"), f.x + 36f + w, f.y - 56f, 31f, 36f, w * 0.05f, Color(0f, 0f, 0f, 0.6f * f.shown))
    p.sprite(art("banner"), f.x + 36f + w, f.y - 56f, 28f, 33f, w * 0.05f, cloth)
    // What they are for, to be told from afar.
    val mark = art(Describe.icon(f.kind))
    p.sprite(mark, f.x + 36f + w, f.y - 59f, 22f, 22f, w * 0.05f, Color(1f, 1f, 1f, f.shown))
  }

  // ---------------------------------------------------------------- words

  /** The plate with the name of a city. */
  private def plate(c: City): Unit = {
    val Plate(left, top, width, height, k) = Plate.of(c, g, eye)
    val color = Banner.color(v, c.owner)
    val size = 17f * k
    p.rect(left - 1.5f * k, top - 1.5f * k, width + 3f * k, height + 3f * k, Color(0f, 0f, 0f, 0.75f))
    p.rect(left, top, width, height, Tint.mix(color, Tint.Dark, 0.62f).withAlpha(0.95f))
    p.rect(left, top, 26f * k, height, color)
    p.sprite(art(Banner.emblem(v, c.owner)), left + 13f * k, top + height / 2f, 18f * k, 18f * k)
    p.text(c.name, Vec2(left + 32f * k, top + 1.5f * k), size, Color.White, bold = true)
    val n = c.population.toString
    p.text(n, Vec2(left + width - 13f * k - Text2D.width(n, size, bold = true) / 2f, top + 1.5f * k), size,
        Color.hex(0xffe0a0),
      bold = true)
    if(c.health < 100) {
      p.rect(left, top - 7f * k, width, 5f * k, Color(0f, 0f, 0f, 0.8f))
      p.rect(left, top - 7f * k, width * c.health / 100f, 5f * k, Color.hex(0xe07a5c))
    }
    if(c.owner == v.me) {
      c.queue.headOption.flatMap(v.rules.product).foreach { made =>
        val done = scala.math.min(1f, c.production.toFloat / scala.math.max(1, made.cost))
        p.rect(left, top + height + 2f * k, width, 4f * k, Color(0f, 0f, 0f, 0.8f))
        p.rect(left, top + height + 2f * k, width * done, 4f * k, Color.hex(0xffb84d))
      }
      // What needs looking at.
      val needs = (if(c.queue.isEmpty) Vector("sleep") else Vector.empty) ++
        (if(v.account(c).surplus < 0) Vector("warning") else Vector.empty)
      needs.zipWithIndex.foreach { case (name, i) =>
        val ix = left + width + (14f + i * 25f) * k
        p.sprite(art("disc"), ix, top + height / 2f, 25f * k, 25f * k, 0f, Color(0.05f, 0.07f, 0.1f, 0.9f))
        p.sprite(art(name), ix, top + height / 2f, 18f * k, 18f * k)
      }
    }
  }
  /** How an attack would go, in a word, over who it is on. */
  private def forecast(): Unit = for(a <- play.aim; f <- a.forecast; c <- play.choice) {
    val foe = v.troopsAt(a.tile).filter(o => v.atWar(o.owner)).map(_.health).maxOption
    val city = v.cityAt(a.tile).nonEmpty
    val (word, rgb) =
      if(f.taken >= c.troop.health) ("They would die", 0xff5a48)
      else if(!city && foe.exists(_ <= f.dealt)) ("They would win", 0x9be07a)
      else if(f.dealt * 10 >= f.taken * 16) ("Good odds", 0x9be07a)
      else if(f.dealt * 13 >= f.taken * 10) ("Even odds", 0xffd27a)
      else ("Bad odds", 0xff8a60)
    val k = scala.math.max(1f, 0.8f / eye.pixelsPerUnit)
    val text = s"$word: deals ${f.dealt}, takes ${f.taken}"
    val size = 19f * k
    val width = Text2D.width(text, size, bold = true) + 22f * k
    val (cx, top) = (x(a.tile), y(a.tile) - 92f * k)
    p.rect(cx - width / 2f - 2f, top - 2f, width + 4f, 30f * k + 4f, Color(0f, 0f, 0f, 0.8f))
    p.rect(cx - width / 2f, top, width, 30f * k, Tint.mix(Color.hex(rgb), Tint.Dark, 0.72f))
    p.text(text, Vec2(cx - width / 2f + 11f * k, top + 2f * k), size, Color.hex(rgb), bold = true)
  }

  /** Where the guide points. */
  private def pointer(): Unit = for(h <- play.hint; (px, py) <- play.spot(h.at)) {
    h.at match {
      case Pointer.Place(t) => hex(t, "hexring", Color.hex(0xffe08a, 0.7f + 0.3f * wave(5f)), 168f)
      case _ => ()
    }
    val up = (if(h.at.isInstanceOf[Pointer.Town]) 48f else 92f) + 10f * wave(5f)
    p.sprite(art("arrow"), px + 2f, py - up + 2f, 54f, 54f, 1.5708f, Color(0f, 0f, 0f, 0.6f))
    p.sprite(art("arrow"), px, py - up, 54f, 54f, 1.5708f, Color.hex(0xffd060))
  }
}
