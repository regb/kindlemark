package kindlemark.game

/** A part of a side's strength, for whoever wants to know why. */
final case class Reason(what: String, percent: Int)

/** What an attack would come to, give or take a fifth. */
final case class Forecast(attack: Int, defense: Int, dealt: Int, taken: Int, forAttack: Vector[Reason],
    forDefense: Vector[Reason])

object Battle {
  /** Who would be fought on a tile: a city, or else its strongest soldier, or else whoever is there. */
  def defender(s: State, against: PlayerId, t: Tile): Option[Troop] =
    s.troopsAt(t).filter(x => s.atWar(x.owner, against)).maxByOption(x => (s.kind(x).strength * x.health, -(x.id: Int)))
  def enemyCity(s: State, against: PlayerId, t: Tile): Option[City] = s.cityAt(t).filter(c => s.atWar(c.owner, against))

  def refusal(s: State, a: Troop, t: Tile): Option[Refusal] = {
    val kind = s.kind(a)
    val d = s.grid.distance(a.tile, t)
    if(!kind.isSoldier) Some(Refusal("They do not fight."))
    else if(a.acted || a.moves <= 0) Some(Refusal("They have done what they can this turn."))
    else if(d == 0 || d > kind.range) Some(Refusal("That is too far."))
    else if(!s.visible(a.owner)(t)) Some(Refusal("Nobody can see that far."))
    else if(defender(s, a.owner, t).isEmpty && enemyCity(s, a.owner, t).isEmpty) Some(Refusal("There is no foe there."))
    else if(!kind.isRanged && kind.water != s.terrain(t).water &&
        enemyCity(s, a.owner, t).isEmpty) Some(Refusal("They cannot get at them."))
    else if(!kind.isRanged && kind.water) Some(Refusal("They cannot land."))
    else None
  }

  def forecast(s: State, a: Troop, t: Tile): Option[Forecast] = if(refusal(s, a, t).nonEmpty) None else {
    val city = enemyCity(s, a.owner, t)
    val foe = defender(s, a.owner, t)
    val ours = reasons(s, a, a.tile, foe.map(_.kind), attacking = true)
    val attack = strength(s, a, ours)
    val (defense, theirs) = city match {
      case Some(c) => cityStrength(s, c, foe)
      case None =>
        val r = reasons(s, foe.get, t, Some(a.kind), attacking = false)
        (strength(s, foe.get, r), r)
    }
    val helpless = city.isEmpty && foe.forall(x => !s.kind(x).isSoldier)
    val ranged = s.kind(a).isRanged
    Some(Forecast(attack, defense, if(helpless) 100 else wound(attack, defense),
        if(ranged || helpless) 0 else wound(defense, attack), ours, theirs))
  }
  private def wound(by: Int, against: Int): Int = Math.max(5, Math.min(100, 30 * by / Math.max(1, against)))

  // In hundredths, so that nothing is lost in between.
  private def strength(s: State, t: Troop, reasons: Vector[Reason]): Int = {
    val base = Math.max(1, s.kind(t).strength) * 100 * (50 + t.health / 2) / 100
    Math.max(1, base * (100 + reasons.map(_.percent).sum) / 100)
  }
  private def reasons(s: State, t: Troop, at: Tile, foe: Option[String], attacking: Boolean): Vector[Reason] = {
    val lit = s.light.isLit(at)
    val light =
      if(s.player(t.owner).isDark) { if(lit) Vector(Reason("In the light", -30)) else Vector.empty }
      else if(!lit) Vector(Reason("In the dark", -25))
      else Vector.empty
    val against = foe.flatMap(f => s.kind(t).against.get(f).map(p => Reason(s"Against ${s.rules.troop(f).name}",
        p))).toVector
    val ground = if(attacking) Vector.empty else s.cover(at).filter(_.shelter > 0).map(c => Reason(c.name,
        c.shelter)).toVector
    val dug = if(attacking || t.dug == 0) Vector.empty else Vector(Reason("Dug in", t.dug * 10))
    light ++ against ++ ground ++ dug
  }
  private def cityStrength(s: State, c: City, garrison: Option[Troop]): (Int, Vector[Reason]) = {
    val walls = c.buildings.toVector.map(s.rules.building).filter(_.defense > 0).map(b => Reason(b.name, b.defense))
    val base = (600 + c.population * 50) * (50 + c.health / 2) / 100 +
      garrison.filter(x => s.kind(x).isSoldier).fold(0)(x => s.kind(x).strength * 40)
    (base * (100 + walls.map(_.percent).sum) / 100, walls)
  }

  private[game] def fight(ch: Change, id: TroopId, t: Tile): Unit = {
    val s = ch.state
    val a = s.troops(id)
    val f = forecast(s, a, t).get
    def vary(n: Int): Int = n * ch.dice.between(80, 120) / 100
    val (dealt, taken) = (vary(f.dealt), vary(f.taken))
    ch.troop(id)(_.copy(acted = true, moves = 0, order = None, dug = 0))
    val ranged = s.kind(a).isRanged
    enemyCity(s, a.owner, t) match {
      case Some(c) =>
        ch.emit(Event.Fought(id, None, a.tile, t, ranged, dealt, taken))
        ch.city(c.id)(x => x.copy(health = Math.max(0, x.health - dealt)))
        hurt(ch, id, taken)
        // Those behind walls are hurt once the walls are down.
        if(ch.state.cities(c.id).health == 0) defender(ch.state, a.owner, t).foreach(d => hurt(ch, d.id, dealt / 2))
        if(!ranged && ch.state.troops.contains(id) && ch.state.cities(c.id).health == 0 &&
            !ch.state.troopsAt(t).exists(x => ch.state.kind(x).isSoldier)) storm(ch, id, c.id)
      case None =>
        val foe = defender(s, a.owner, t).get
        ch.emit(Event.Fought(id, Some(foe.id), a.tile, t, ranged, dealt, taken))
        if(s.kind(foe).isSoldier || s.player(a.owner).isDark || ranged) {
          hurt(ch, foe.id, dealt)
          hurt(ch, id, taken)
        }
        advance(ch, id, t, ranged)
    }
  }
  private def hurt(ch: Change, id: TroopId, by: Int): Unit = if(by > 0) ch.state.troops.get(id).foreach { t =>
    if(t.health > by) ch.troop(id)(_.copy(health = t.health - by))
    else {
      ch.remove(id)
      ch.emit(Event.Fell(id, t.tile))
    }
  }
  /** Whoever has won a tile hand to hand goes there, and takes those who do not fight. */
  private def advance(ch: Change, id: TroopId, t: Tile,
      ranged: Boolean): Unit = if(!ranged) ch.state.troops.get(id).foreach { a =>
    val there = ch.state.troopsAt(t).filter(x => ch.state.atWar(x.owner, a.owner))
    if(!there.exists(x => ch.state.kind(x).isSoldier)) {
      capture(ch, a.owner, there)
      if(Movement.canStop(ch.state, a.owner, ch.state.kind(a), t, Some(id))) {
        ch.troop(id)(_.copy(tile = t))
        ch.emit(Event.Moved(id, Vector(a.tile, t)))
        ch.look(a.owner)
      }
    }
  }
  private def capture(ch: Change, by: PlayerId, all: Vector[Troop]): Unit = all.foreach { x =>
    if(ch.state.player(by).isDark || ch.state.troopsAt(x.tile).exists(o => o.id != x.id && o.owner == by &&
        !ch.state.kind(o).isSoldier)) {
      ch.remove(x.id)
      ch.emit(Event.Fell(x.id, x.tile))
    } else {
      ch.troop(x.id)(_.copy(owner = by, moves = 0, order = None, auto = false))
      ch.emit(Event.Captured(x.id, by))
    }
  }
  private def storm(ch: Change, id: TroopId, city: CityId): Unit = {
    val a = ch.state.troops(id)
    val c = ch.state.cities(city)
    capture(ch, a.owner, ch.state.troopsAt(c.tile))
    if(ch.state.player(a.owner).isDark) {
      // The dark holds no cities: it puts out what it can, and leaves.
      ch.city(city)(x => x.copy(population = Math.max(1, x.population - 1), health = 40, production = 0))
      ch.emit(Event.Ravaged(city))
    } else {
      ch.city(city)(x => x.copy(owner = a.owner, population = Math.max(1, x.population - 1), health = 30,
          queue = Vector.empty, production = 0, focus = Focus.Balanced,
        buildings = x.buildings.filterNot(b => ch.state.rules.building(b).defense > 0)))
      ch.troop(id)(_.copy(tile = c.tile))
      ch.emit(Event.Taken(city, c.owner, a.owner))
      ch.look(a.owner)
      Turns.checkLife(ch, c.owner)
    }
  }
}
