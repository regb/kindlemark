package kindlemark
package core

import kindlemark.game._

/** Turns what has happened into what is seen, heard and told. */
final class Showing(play: Play, before: PlayerView, events: Vector[Event]) {
  private val v = play.v
  private val g = play.g
  private val fx = play.effects
  private def sound(name: String, volume: Float): Unit = play.services.play(name, volume)
  private def x(t: Tile): Float = Geo.x(g, t)
  private def y(t: Tile): Float = Geo.y(g, t)
  private def sees(t: Tile): Boolean = v.sees(t) || before.sees(t)
  private def city(id: CityId): Option[City] = v.city(id).orElse(before.city(id))
  private def mine(id: CityId): Option[City] = v.city(id).filter(_.owner == v.me)
  private def troop(id: TroopId): Option[Troop] = before.troop(id).orElse(v.troop(id))
  private def news(icon: String, text: String, tile: Option[Tile] = None): Unit =
    play.news = (play.news :+ News(icon, text, tile)).takeRight(7)
  private def name(o: PlayerId): String = Banner.name(v, o)

  def run(): Unit = {
    // Who falls in a fight does so once it is seen: what follows it tells.
    val fell = events.collect { case Event.Fell(id, _) => id }.toSet
    events.foreach(show(_, fell))
    events.collect { case Event.Fell(id, _) => id }.foreach(play.figures.fell)
  }

  private def show(e: Event, fell: Set[TroopId]): Unit = e match {
    case Event.Moved(id, path) => play.figures.moved(v, id, path)
    case f: Event.Fought => fought(f, fell)
    case Event.Fell(id, t) => troop(id).filter(_.owner == v.me).foreach { x =>
      news("fallen", s"Our ${v.kind(x).name.toLowerCase} have fallen.", Some(t))
    }
    case Event.Captured(id, by) => troop(id).foreach { x =>
      val who = v.kind(x).name.toLowerCase
      if(by == v.me) news("peace", s"We have taken their $who.", Some(x.tile))
      else if(x.owner == v.me) news("warning", s"${name(by)} have taken our $who.", Some(x.tile))
    }
    case Event.Founded(id) => city(id).foreach { c =>
      sound("found", 0.7f)
      fx.burst(x(c.tile), y(c.tile), 34, 0xffc764, 170f)
      if(c.owner != v.me) news("holdicon", s"${name(c.owner)} have founded ${c.name}.", Some(c.tile))
    }
    case Event.Taken(id, from, by) => city(id).foreach { c =>
      sound(if(by == v.me) "win" else "war", 0.6f)
      fx.burst(x(c.tile), y(c.tile), 50, 0xff7a4a, 210f)
      fx.quake(10f)
      val who = if(by == v.me) s"We have taken ${c.name} from ${name(from)}!"
        else if(from == v.me) s"{-${name(by)} have taken ${c.name} from us!}"
        else s"${name(by)} have taken ${c.name} from ${name(from)}."
      news("conquest", who, Some(c.tile))
    }
    case Event.Ravaged(id) => city(id).foreach { c =>
      sound("snuff", 0.8f)
      fx.burst(x(c.tile), y(c.tile), 34, 0x8a5ac8, 130f)
      if(c.owner == v.me) news("dread", s"{-The dark has ravaged ${c.name}.}", Some(c.tile))
    }
    case Event.Grew(id) => mine(id).foreach { c =>
      news("people", s"${c.name} has grown to ${c.population}.", Some(c.tile))
    }
    case Event.Starved(id) => mine(id).foreach(c => news("warning", s"{-People of ${c.name} starve.}", Some(c.tile)))
    case Event.Made(id, what) => made(id, what)
    case Event.Improved(t, i) => if(v.ownerAt(t).contains(v.me)) {
      sound("built", 0.4f)
      fx.burst(x(t), y(t), 16, 0xffd27a, 90f)
      news("raiseicon", s"Workers have made a ${v.rules.improvement(i).name.toLowerCase}.", Some(t))
    }
    case Event.Discovered(_, id) =>
      sound("lore", 0.7f)
      val what = Describe.unlocks(v.rules, id).map(_._2).mkString(", ")
      val tech = v.rules.tech(id).name
      news("lore", if(what.isEmpty) s"We know $tech now." else s"We know $tech now: {*$what}.")
      play.say(s"$tech is known")
    case Event.Arrived(_, t) => if(sees(t) && !v.troopsAt(t).exists(_.owner == v.me)) fx.burst(x(t), y(t), 12,
        0x8a5ac8, 70f)
    case Event.Met(a, b) =>
      sound("peace", 0.6f)
      play.tell(Ask.Met(if(a == v.me) b else a))
    case Event.WarDeclared(a, b) =>
      if(a == v.me || b == v.me) {
        sound("war", 0.9f)
        fx.flashes(0xc03030, 0.4f)
        if(b == v.me) play.tell(Ask.AtWar(a))
      } else news("war", s"${name(a)} are at war with ${name(b)}.")
    case Event.Agreed(a, b, t) => if(a == v.me || b == v.me) {
      sound("peace", 0.8f)
      val other = name(if(a == v.me) b else a)
      news(if(t == Treaty.Peace) "peace" else "trade",
        if(t == Treaty.Peace) s"We are at peace with $other." else s"We trade with $other: 1 [trade] for each of our cities.")
    }
    case Event.Offered(o) => if(o.to == v.me) sound("select", 0.7f)
    case Event.Declined(o) => if(o.from == v.me)
      news("disband", s"${name(o.to)} do not want ${if(o.treaty == Treaty.Peace) "peace" else "to trade"}.")
    case Event.Broke(_, id) => news("warning",
      s"{-We could not pay our ${troop(id).fold("soldiers")(x => v.kind(x).name.toLowerCase)}, who went home.}")
    case Event.Perished(o) =>
      sound("war", 0.5f)
      news("fallen", s"${name(o)} are no more.")
    case Event.NightFell(_) =>
      sound("night", 0.8f)
      fx.flashes(0x3a1a6a, 0.7f)
      play.say("Night falls")
      news("dread", "Night: our light shrinks, and things come out of the dark.")
    case Event.DayBroke(_) =>
      sound("dawn", 0.8f)
      fx.flashes(0xffc080, 0.7f)
      play.say("Day breaks")
      news("sun", "Day: what came out of the dark burns away.")
    case Event.TurnBegan(_) | Event.Ended(_) => ()
  }

  private def made(id: CityId, what: String): Unit = for(p <- v.rules.product(what)) mine(id) match {
    case Some(c) =>
      val great = p match { case b: Building => b.unique; case _ => false }
      sound(if(great) "win" else "built", 0.5f)
      if(great) fx.flashes(0xffd98a, 0.5f)
      news(Describe.icon(p), s"${c.name} has made ${p.name}.", Some(c.tile))
    case None => city(id).foreach { c =>
      sound("warning", 0.6f)
      news("marvel", s"{-${name(c.owner)} have built ${p.name}.}", Some(c.tile))
    }
  }

  private def fought(e: Event.Fought, fell: Set[TroopId]): Unit = if(sees(e.from) || sees(e.to)) {
    if(e.ranged) fx.after(0.3f)(sound(if(e.dealt > 35) "shot" else "loose", 0.7f))
    val (fx0, fy0) = (x(e.from), y(e.from))
    val (tx, ty) = (x(e.to), y(e.to))
    val died = e.on.filter(fell)
    val dark = died.flatMap(troop).exists(t => v.kind(t).dark)
    play.figures.fought(e, fell) {
      if(!e.ranged) sound("clash", 0.7f)
      if(died.nonEmpty || fell(e.by)) sound("fall", 0.6f)
      fx.burst(tx, ty, 16, 0xffb060, 150f)
      if(e.on.isEmpty) {
        fx.burst(tx, ty - 20f, 12, 0xd0c0a0, 90f)
        fx.smoke(tx, ty - 20f, 6)
      }
      if(dark) fx.burst(tx, ty, 26, 0x8a5ac8, 110f)
      fx.number(tx, ty - 20f, s"-${e.dealt}", 0xffd27a)
      if(e.taken > 0) fx.number(fx0, fy0 - 20f, s"-${e.taken}", 0xff8a70)
      fx.quake(e.dealt * 0.12f)
    }
  }
}
