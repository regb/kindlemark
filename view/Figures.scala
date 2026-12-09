package kindlemark
package core

import scala.collection.mutable

import sgl.engine.gameobject.Color
import sgl.engine.gameobject.render2d.{Painter2D, Texture2D}
import kindlemark.game._

/** A picture of someone in the middle of something, cut close: where it begins from where they stand, in its own
  * pixels.
  */
final class Frame(val texture: Texture2D, val x: Float, val y: Float, val width: Float, val height: Float) {
  /** Draws it where feet are, turned about them. */
  def draw(p: Painter2D, footX: Float, footY: Float, k: Float, left: Boolean, color: Color, turn: Float = 0f,
      tall: Float = 1f): Unit = {
    val w = width * k
    val h = height * k * tall
    val ox = (if(left) -(x + width / 2f) else x + width / 2f) * k
    val oy = (y + height / 2f) * k * tall
    val c = if(turn == 0f) 1f else scala.math.cos(turn).toFloat
    val s = if(turn == 0f) 0f else scala.math.sin(turn).toFloat
    p.sprite(texture, footX + ox * c - oy * s, footY + ox * s + oy * c, w, h, turn, color,
      if(left) 1f else 0f, 0f, if(left) 0f else 1f, 1f)
  }
}

/** One pose: what has its own colors, and what has those of a nation. */
final class Pose(val plain: Frame, val cloth: Option[Frame]) {
  def draw(p: Painter2D, x: Float, y: Float, k: Float, left: Boolean, white: Color, tint: Color, turn: Float = 0f,
      tall: Float = 1f): Unit = {
    plain.draw(p, x, y, k, left, white, turn, tall)
    cloth.foreach(_.draw(p, x, y, k, left, tint, turn, tall))
  }
}

/** All poses of a kind of troop: standing, on the way, and striking. What is
  * made of dark, or is a craft, has no more than one that moves by itself.
  */
final class Cast(val still: Pose, val walk: Array[Pose], val blow: Array[Pose], val many: Int, val craft: Boolean)

/** Pictures of troops, by what they are made of. */
final class Casts(frames: String => Option[Frame]) {
  private val made = mutable.HashMap.empty[String, Cast]
  private def pose(id: String): Option[Pose] = frames("c_" + id).map(f => new Pose(f, frames("t_" + id)))
  private def series(id: String, n: Int): Array[Pose] = (0 until n).flatMap(i => pose(id + i)).toArray

  def of(k: TroopKind): Cast = made.getOrElseUpdate(k.id, if(k.dark) dark(k.id) else {
    val id = k.body + "_" + k.arm
    val walk = series(id + "_w", 6)
    pose(id + "_i") match {
      case Some(still) => new Cast(still, walk, series(id + "_b", 4), if(k.body == "birds") 2 else 3, craft = false)
      case None => new Cast(walk.head, walk, series(id + "_b", 4), 1, craft = true)
    }
  })
  private def dark(id: String): Cast = {
    val all = (0 until 6).flatMap(i => frames(s"m_${id}_w$i")).map(new Pose(_, None)).toArray
    new Cast(all.head, all, Array.empty, if(id == "wisp") 3 else 1, craft = true)
  }
}

object Places {
  /** Where those of a troop stand, from the back to the front. */
  private val three = Array((-17f, -5f), (17f, -6f), (1f, 7f))
  private val two = Array((-13f, -5f), (13f, 5f))
  private val one = Array((0f, 0f))
  def of(n: Int): Array[(Float, Float)] = if(n == 3) three else if(n == 2) two else one
}

/** A troop as it is seen: it takes its time over what has already happened. */
final class Figure(var troop: Troop, val kind: TroopKind, val cast: Cast) {
  import Figure._

  var x = 0f
  var y = 0f
  var placed = false
  var left = false
  var walking = false
  /** How far along it is, in paces. */
  var pace = 0f
  /** The way it is on, if any, and how far it has got: below nothing it has yet to leave. */
  var way: Vector[Tile] = Vector.empty
  var at = 0f
  /** Since a blow began, or less than none; and where to. */
  var blow: Float = -1f
  var ranged = false
  var toX = 0f
  var toY = 0f
  /** Since it was hurt. */
  var hurt = 9f
  /** What is shown of its health, and blows that are still on their way to it. */
  var health: Float = troop.health.toFloat
  var coming = 0
  /** When it has done all it is to do. */
  var busyUntil = 0f
  var shown = 0f
  /** It is not there any more, or cannot be seen; and whether it is because it fell. */
  var gone = false
  var doomed = false
  /** Those who have fallen: where they stood, and since when. */
  private val fallen = mutable.ArrayBuffer.empty[Array[Float]]
  private var standing = -1

  def update(dt: Float): Unit = {
    if(coming == 0 && !gone) health += (troop.health - health) * scala.math.min(1f, dt * 6f)
    hurt += dt
    shown = if(gone && !doomed) scala.math.max(0f, shown - dt * 2.4f) else scala.math.min(1f, shown + dt * 3f)
    if(blow >= 0f) {
      blow += dt
      if(blow > Blow) blow = -1f
    }
    // Fewer are left as they tire. Those who were never there have not fallen.
    val now =
      if(health <= 0.5f && (gone || doomed)) 0
      else scala.math.max(1, scala.math.min(cast.many, scala.math.ceil(health / 100f * cast.many - 0.05f).toInt))
    if(standing < 0) standing = now
    while(standing > now) {
      standing -= 1
      val at = Places.of(cast.many)(standing)
      fallen += Array(at._1, at._2, 0f)
    }
    standing = now
    fallen.foreach(_(2) += dt)
    fallen.filterInPlace(_(2) < 1.6f)
  }
  /** Nothing of it is left to be seen. */
  def over: Boolean = gone && coming == 0 && fallen.isEmpty && (standing == 0 || (!doomed && shown <= 0f))

  private def lean: (Float, Float) =
    if(blow < 0f || ranged) (0f, 0f)
    else {
      // Back, there, and home again.
      val t = blow / Blow
      val k =
        if(t < 0.28f) -0.1f * scala.math.sin(t / 0.28f * 1.5708f).toFloat
        else if(t < 0.42f) -0.1f + 0.62f * (t - 0.28f) / 0.14f
        else { val u = 1f - (t - 0.42f) / 0.58f; 0.52f * u * u }
      ((toX - x) * k, (toY - y) * k)
    }

  def draw(p: Painter2D, art: Art, time: Float, color: Color, light: Float): Unit = {
    val (lx, ly) = lean
    val places = Places.of(cast.many)
    val white = Color(light, light, light, shown)
    val tint = Tint.mix(Tint.mix(color, Color.White, 0.18f), Tint.Dark, 1f - light).withAlpha(shown)
    val flinch = if(hurt < 0.3f) scala.math.sin(hurt * 44.0).toFloat * 3.4f * (1f - hurt / 0.3f) else 0f
    fallen.foreach(drawFallen(p, _, tint))
    for(i <- 0 until standing) {
      val phase = i * 1.3f + troop.id * 0.7f
      val since = if(blow >= 0f) scala.math.max(0f, blow - i * 0.05f) else -1f
      val (pose, turn0, tall) = posed(time, i, phase, since)
      var turn = turn0
      val px = x + places(i)._1 + lx + flinch
      var py = y + places(i)._2 + ly
      if(kind.water) {
        py += 2.2f * scala.math.sin(time * 1.5f + phase).toFloat
        turn = 0.035f * scala.math.sin(time * 1.1f + phase).toFloat
      } else if(kind.dark) py += 2f * scala.math.sin(time * 2.4f + phase).toFloat
      // What shoots is thrown back.
      if(ranged && cast.blow.isEmpty && since > 0.32f * Blow)
        turn += (if(left) 0.08f else -0.08f) * scala.math.max(0f, 1f - (since - 0.32f * Blow) * 4f)
      val size = if(kind.dark) K * (if(cast.many > 1) 0.62f else 1.05f) else K
      if(!kind.water) {
        val width = if(kind.dark && cast.many == 1) 74f else 34f
        p.sprite(art("soft"), px, y + places(i)._2 + ly + 1f, width, 13f, 0f, Color(0f, 0f, 0f, 0.6f * shown))
      }
      pose.draw(p, px, py, size, left, white, tint, turn, tall)
      if(hurt < 0.16f) p.additive {
        pose.plain.draw(p, px, py, size, left, Color(1f, 0.72f, 0.5f, 0.75f * (1f - hurt / 0.16f)), turn, tall)
      }
    }
    if(!cast.craft && standing > 0 && kind.gear.nonEmpty)
      p.sprite(art("g_" + kind.gear), x + (if(left) 30f else -30f), y - 5f, 34f, 34f, 0f, white)
  }
  /** How the one of some place in it stands: in which pose, how far turned, how tall. */
  private def posed(time: Float, i: Int, phase: Float, since: Float): (Pose, Float, Float) = {
    val t = since / Blow
    val beat = if(since < 0f || t >= 0.86f) -1 else if(t < 0.22f) 0 else if(t < 0.4f) 1 else if(t < 0.62f) 2 else 3
    if(beat >= 0 && cast.blow.nonEmpty) (cast.blow(beat), 0f, 1f)
    else if(cast.craft) {
      val rate = if(kind.dark) 7f else 2.6f
      (cast.walk((time * rate + phase).toInt % cast.walk.length), 0f, 1f)
    } else if(walking) (cast.walk((((pace + i * 0.31f) * 6f).toInt % 6 + 6) % 6), 0f, 1f)
    else if(works && cast.blow.nonEmpty) {
      // At work: one swing after another, each in their own time.
      val u = (time * 0.9f + i * 0.37f) % 1f
      (cast.blow(if(u < 0.35f) 0 else if(u < 0.45f) 1 else if(u < 0.7f) 2 else 3), 0f, 1f)
    } else {
      val breath = 1f + 0.016f * scala.math.sin(time * 2.1f + phase).toFloat
      (cast.still, 0.022f * scala.math.sin(time * 0.9f + phase * 2f).toFloat, breath)
    }
  }
  def works: Boolean = troop.order.exists { case _: Order.Improving => true; case _ => false }

  private def drawFallen(p: Painter2D, f: Array[Float], tint: Color): Unit = {
    val t = scala.math.min(1f, f(2) / 0.4f)
    val side = if(left) 1f else -1f
    val a = scala.math.min(1f, (1.6f - f(2)) / 0.7f)
    val (fx, fy) = (x + f(0), y + f(1))
    // Who is made of dark comes apart; the rest lie down.
    if(kind.dark) cast.still.draw(p, fx, fy, K * (1f + t * 0.25f), left, Color(1f, 1f, 1f, a * (1f - t * 0.9f)), tint,
      side * t * 0.25f, 1f - t * 0.75f)
    else if(cast.craft) cast.still.draw(p, fx, fy + t * 20f, K, left, Color(1f, 1f, 1f, a * (1f - t * 0.6f)),
      tint.withAlpha(a * (1f - t * 0.6f)), side * t * 0.25f, 1f - t * 0.3f)
    else cast.still.draw(p, fx, fy, K, left, Color(0.85f, 0.85f, 0.85f, a), tint.withAlpha(a), side * t * t * 1.5f)
  }
}
object Figure {
  /** How long a blow takes, and when in it it lands. */
  val Blow = 0.78f
  val Lands = 0.36f
  /** World units to a pixel of their pictures. */
  val K = 0.48f
  /** From the middle of a tile to where one stands on it. */
  val Feet = 22f
}

/** Everyone who is seen, and what they are in the middle of. */
final class Figures(g: Grid, art: Art, eye: Eye, effects: Effects, quick: () => Boolean) {
  import Figure.{Blow, Feet, Lands}

  private val all = mutable.HashMap.empty[TroopId, Figure]
  private def haste: Float = if(quick()) 2.2f else 1f
  private def speed: Float = 3.4f * haste

  def get(id: TroopId): Option[Figure] = all.get(id)
  def inOrder: Vector[Figure] = all.valuesIterator.toVector.sortBy(f => (f.y, f.troop.id: Int))
  /** Those at a point, the closest to it first. */
  def at(x: Float, y: Float): Vector[Troop] = {
    def far(f: Figure): Float = scala.math.hypot(eye.near(f.x) - eye.near(x), f.y - 18f - y).toFloat
    all.valuesIterator.filter(f => !f.gone && scala.math.abs(eye.near(f.x) - eye.near(x)) < 24f && y > f.y - 58f &&
      y < f.y + 8f).toVector.sortBy(f => (far(f), f.troop.id: Int)).map(_.troop)
  }
  /** Whether someone is still on their way, or in a fight. */
  def isBusy: Boolean = all.valuesIterator.exists(f => f.way.nonEmpty || f.coming > 0)

  private def figure(v: PlayerView, t: Troop): Figure =
    all.getOrElseUpdate(t.id, new Figure(t, v.kind(t), art.casts.of(v.kind(t))))
  /** When one who may be in the middle of something could begin something else. */
  private def free(f: Figure): Float =
    scala.math.min(effects.time + 2.5f, scala.math.max(effects.time, f.busyUntil))

  def moved(v: PlayerView, id: TroopId, path: Vector[Tile]): Unit = v.troop(id).foreach { t =>
    val f = figure(v, t)
    val start = free(f)
    if(!f.placed) {
      f.placed = true
      f.x = eye.nearX(path.head)
      f.y = Geo.y(g, path.head) + Feet
    }
    f.busyUntil = start + (path.size - 1) / speed
    f.way = path
    f.at = -(start - effects.time) * speed
  }

  /** Two meet: the one strikes, and then what comes of it is seen. */
  def fought(e: Event.Fought, fell: Set[TroopId])(landed: => Unit): Unit = {
    val by = all.get(e.by)
    val on = e.on.flatMap(all.get)
    val start = (by ++ on).map(free).maxOption.getOrElse(effects.time)
    val wait = start - effects.time
    val flight = if(e.ranged) (0.18f + 0.11f * g.distance(e.from, e.to)) / haste else 0f
    val hit = wait + Lands / haste + flight
    val x0 = eye.nearX(e.from)
    val y0 = Geo.y(g, e.from) + Feet
    val x1 = { val b = eye.nearX(e.to); b + scala.math.round((x0 - b) / Geo.width(g)) * Geo.width(g) }
    val y1 = Geo.y(g, e.to) + Feet
    val lost = fell(e.by)
    by.foreach { f =>
      f.busyUntil = start + Blow / haste
      f.doomed |= lost
      if(e.taken > 0) f.coming += 1
      effects.after(wait) {
        f.blow = 0f
        f.ranged = e.ranged
        f.left = x1 < x0 - 1f
        f.toX = f.x + (x1 - x0)
        f.toY = f.y + (y1 - y0)
      }
      if(e.ranged) effects.after(wait + Lands * 0.92f / haste) {
        val muzzle = x0 + (if(x1 < x0 - 1f) -26f else 26f)
        effects.shoots(muzzle, y0 - 26f, x1, y1 - 14f, if(f.kind.dark) "spit" else f.kind.arm, flight)
        if(f.kind.arm == "guns") {
          effects.burst(muzzle, y0 - 26f, 7, 0xffd890, 60f)
          effects.smoke(muzzle, y0 - 24f, 5)
        }
      }
    }
    on.foreach { f =>
      f.coming += 1
      f.busyUntil = scala.math.max(f.busyUntil, effects.time + hit + 0.3f)
      f.doomed |= fell(f.troop.id)
      if(!e.ranged) {
        effects.after(wait + 0.1f) { f.left = x1 > x0 + 1f }
        // They give some of it back.
        if(e.taken > 0) effects.after(wait + (Lands - 0.12f) / haste) {
          if(f.blow < 0f) {
            f.blow = 0.12f
            f.ranged = false
            f.toX = f.x + (x0 - x1) * 0.4f
            f.toY = f.y + (y0 - y1) * 0.4f
          }
        }
      }
    }
    def wound(f: Figure, by: Int): Unit = {
      f.coming -= 1
      f.hurt = 0f
      f.health = if(fell(f.troop.id)) 0f else scala.math.max(1f, f.health - by)
    }
    effects.after(hit) {
      on.foreach(wound(_, e.dealt))
      if(e.taken > 0) by.foreach(wound(_, e.taken))
      landed
    }
  }
  def fell(id: TroopId): Unit = all.get(id).foreach { f =>
    f.doomed = true
    if(f.coming == 0) f.health = 0f
  }

  def update(v: PlayerView, dt: Float): Unit = {
    val width = Geo.width(g)
    val here = mutable.HashMap.empty[Tile, Int]
    val crowds = v.troopsSeen.toVector.groupBy(_.tile).view.mapValues(_.size).toMap
    val seen = v.troopsSeen.toVector.sortBy(t => (t.tile: Int, t.id: Int))
    seen.foreach { t =>
      val f = figure(v, t)
      f.troop = t
      f.gone = false
      val n = here.getOrElse(t.tile, 0)
      here(t.tile) = n + 1
      if(f.way.nonEmpty) f.at += dt * speed
      if(f.way.nonEmpty && f.at >= f.way.size - 1) f.way = Vector.empty
      if(f.way.nonEmpty) follow(f, dt) else settle(v, f, n, crowds(t.tile), dt)
    }
    val ids = seen.iterator.map(_.id).toSet
    all.valuesIterator.foreach { f =>
      if(!ids(f.troop.id)) {
        f.gone = true
        f.walking = false
        f.way = Vector.empty
        f.x += scala.math.round((eye.x - f.x) / width) * width
      }
      f.update(dt)
      if(f.blow >= 0f) f.blow += dt * (haste - 1f)
      if(!f.gone) toil(f, dt)
    }
    all.filterInPlace((_, f) => !f.over)
  }
  /** Goes along its way. */
  private def follow(f: Figure, dt: Float): Unit = {
    val width = Geo.width(g)
    val at = scala.math.max(0f, f.at)
    val i = scala.math.min(f.way.size - 2, at.toInt)
    val ax = eye.nearX(f.way(i))
    val bx0 = eye.nearX(f.way(i + 1))
    val bx = bx0 + scala.math.round((ax - bx0) / width) * width
    val ay = Geo.y(g, f.way(i))
    val tx = ax + (bx - ax) * (at - i)
    val ty = ay + (Geo.y(g, f.way(i + 1)) - ay) * (at - i) + Feet
    f.x += scala.math.round((tx - f.x) / width) * width
    f.walking = f.at > 0f
    if(f.walking) {
      f.pace += dt * 1.9f * haste
      if(scala.math.abs(bx - ax) > 1f) f.left = bx < ax
      val k = scala.math.min(1f, dt * 22f)
      f.x += (tx - f.x) * k
      f.y += (ty - f.y) * k
    }
  }
  /** Stands where it is, beside those who were there before. */
  private def settle(v: PlayerView, f: Figure, n: Int, of: Int, dt: Float): Unit = {
    val width = Geo.width(g)
    val t = f.troop.tile
    val city = v.cityAt(t).nonEmpty
    // Two stand side by side, in a city on both sides of its tower.
    val side = if(city) 27f else if(of > 1) 21f else 0f
    val tx = eye.nearX(t) + (if(n % 2 == 0) side else -side)
    val ty = Geo.y(g, t) + (if(city) 13f else 0f) + Feet
    f.x += scala.math.round((tx - f.x) / width) * width
    if(!f.placed || scala.math.abs(tx - f.x) > 300f) {
      f.x = tx
      f.y = ty
      f.placed = true
    }
    f.walking = scala.math.hypot(tx - f.x, ty - f.y) > 4.0
    if(f.walking) f.pace += dt * 1.9f
    val k = scala.math.min(1f, dt * 9f)
    f.x += (tx - f.x) * k
    f.y += (ty - f.y) * k
  }
  /** Sparks of those at work, dust of those who walk, and what comes off the dark. */
  private def toil(f: Figure, dt: Float): Unit = {
    val w = effects.whim
    if(f.kind.dark) {
      if(w.chance(dt * 1.5f))
        effects.mote(f.x + w.around(40f), f.y - w.unit() * 34f, 0f, -14f, 0.9f, 10f, 0x7a40c0, 0.55f)
    } else {
      if(f.works && w.chance(dt * 1.6f)) effects.burst(f.x + (if(f.left) -20f else 20f), f.y - 6f, 3, 0xffd27a, 46f)
      if(f.walking && !f.cast.craft && w.chance(dt * 7f)) effects.dust(f.x, f.y)
    }
  }
}
