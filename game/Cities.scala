package kindlemark.game

/** What a city makes in a turn, and how it comes about. */
final case class CityAccount(
    worked: Vector[Tile], land: Yields, buildings: Yields, percent: Yields, trade: Int, total: Yields, eaten: Int
) {
  def surplus: Int = total.food - eaten
}

object CityAccount {
  private val Center = Yields(food = 3, production = 3, gold = 2)

  /** What a tile would give if it were worked. */
  def tileYields(s: State, t: Tile): Yields =
    (s.terrain(t).yields + s.cover(t).fold(Yields.none)(_.yields) + s.resource(t).fold(Yields.none)(_.yields) +
      s.improvement(t).fold(Yields.none)(improved(s, t, _))).floor

  private def improved(s: State, t: Tile, i: Improvement): Yields = i.better match {
    case Some((tech, more)) if s.ownerAt(t).exists(p => s.player(p).techs(tech)) => i.yields + more
    case _ => i.yields
  }

  /** Land that a city may work: its own, in the light, with no foe on it. */
  def workable(s: State, c: City): Vector[Tile] =
    s.grid.within(c.tile, 4).filter { t =>
      t != c.tile && s.light.cityAt(t).contains(c.id) && s.light.isLit(t) && !s.terrain(t).blocked &&
          s.cityAt(t).isEmpty &&
        !s.troopsAt(t).exists(x => s.atWar(x.owner, c.owner))
    }

  private[game] def of(s: State, c: City): CityAccount = {
    val worked = assign(s, c, workable(s, c))
    val fromLand = worked.map(tileYields(s, _)).foldLeft(Center)(_ + _)
    val built = c.buildings.toVector.map(s.rules.building)
    val flat = built.map(_.yields).foldLeft(Yields.none)(_ + _)
    val percent = built.map(_.percent).foldLeft(Yields.none)(_ + _)
    val trade = s.living.count(o => o.id != c.owner && s.relation(o.id, c.owner).exists(_.trade))
    val people = Yields(science = (c.population + 1) / 2)
    val full = (fromLand + flat + people + Yields(gold = trade)).percent(percent)
    val total = if(s.player(c.owner).human) full else full.part(s.options.rivalPercent)
    CityAccount(worked, fromLand, flat + people, percent, trade, total, c.population * 2)
  }

  /** People go where it does most good, food coming first for as long as they need it. */
  private def assign(s: State, c: City, from: Vector[Tile]): Vector[Tile] = {
    val yields = from.map(t => t -> tileYields(s, t)).toMap
    val fixed = Center.food + c.buildings.iterator.map(s.rules.building(_).yields.food).sum
    def worth(y: Yields, hungry: Boolean): Int = {
      val (f, p, sc, g) = c.focus match {
        case Focus.Balanced => (3, 4, 3, 2)
        case Focus.Food => (8, 3, 2, 2)
        case Focus.Production => (3, 9, 2, 2)
        case Focus.Science => (3, 3, 9, 2)
        case Focus.Gold => (3, 3, 2, 9)
      }
      y.food * (if(hungry) f + 6 else f) + y.production * p + y.science * sc + y.gold * g
    }
    @annotation.tailrec def go(chosen: Vector[Tile], left: Vector[Tile], food: Int): Vector[Tile] =
      if(chosen.size >= c.population || left.isEmpty) chosen
      else {
        val best = left.maxBy(t => (worth(yields(t), food < c.population * 2), -(t: Int)))
        go(chosen :+ best, left.filterNot(_ == best), food + yields(best).food)
      }
    go(Vector.empty, from, fixed)
  }
}

private[game] object Cities {
  /** Why a city cannot make something, if it cannot. */
  def refusal(s: State, c: City, p: Product): Option[Refusal] = {
    val owner = s.player(c.owner)
    if(p.tech.exists(t => !owner.techs(t))) Some(Refusal(s"Needs ${s.rules.tech(p.tech.get).name}."))
    else p match {
      case b: Building =>
        if(c.buildings(b.id)) Some(Refusal("It is built already."))
        else if(c.queue.contains(b.id)) Some(Refusal("It is being built already."))
        else if(b.after.exists(a => !has(s, c, a))) Some(Refusal(s"Needs ${s.rules.building(b.after.get).name}."))
        else if(b.unique && s.citiesOf(c.owner).exists(x => x.id != c.id &&
            (x.buildings(b.id) || x.queue.contains(b.id)))) Some(Refusal("Another of our cities has it."))
        else None
      case k: TroopKind =>
        if(k.dark) Some(Refusal("Nobody makes these."))
        else if(k.water && !s.grid.neighbors(c.tile).exists(t => s.terrain(t).water)) Some(Refusal("The city is not on water."))
        else None
    }
  }
  // Parts of what is unique may be in any of our cities.
  private def has(s: State, c: City, after: String): Boolean =
    if(s.rules.building(after).unique) s.citiesOf(c.owner).exists(_.buildings(after)) else c.buildings(after)

  /** What finishing the first of the queue at once costs. */
  def rushCost(s: State, c: City): Option[Int] = c.queue.headOption.flatMap(s.rules.product).map(p => Math.max(0,
      p.cost - c.production) * 3 + 10)

  def turn(ch: Change, id: CityId): Unit = {
    val c = ch.state.cities(id)
    val a = ch.state.account(id)
    grow(ch, c, a)
    make(ch, id, a.total.production)
    ch.city(id)(x => x.copy(health = Math.min(100, x.health + 10)))
  }

  private def grow(ch: Change, c: City, a: CityAccount): Unit = {
    val food = c.food + a.surplus
    if(food >= c.growsAt) {
      ch.city(c.id)(x => x.copy(population = x.population + 1, food = food - c.growsAt))
      ch.emit(Event.Grew(c.id))
    } else if(food < 0 && c.population > 1) {
      ch.city(c.id)(x => x.copy(population = x.population - 1, food = 0))
      ch.emit(Event.Starved(c.id))
    } else ch.city(c.id)(_.copy(food = Math.max(0, food)))
  }

  def make(ch: Change, id: CityId, production: Int): Unit = {
    val c = ch.state.cities(id)
    c.queue.headOption match {
      // A little is kept for what comes next.
      case None => ch.city(id)(x => x.copy(production = Math.min(20, x.production + production)))
      case Some(head) =>
        val p = ch.state.rules.product(head).get
        val sum = c.production + production
        if(sum < p.cost) ch.city(id)(_.copy(production = sum))
        else finish(ch, c, p, sum - p.cost)
    }
  }
  private def finish(ch: Change, c: City, p: Product, left: Int): Unit = {
    val done = p match {
      case b: Building =>
        ch.city(c.id)(x => x.copy(buildings = x.buildings + b.id))
        if(b.wins) ch.end(c.owner, Victory.Lantern)
        true
      case k: TroopKind =>
        // It waits until there is room for it.
        Movement.room(ch.state, c.owner, k, c.tile, near = true).map(t => ch.add(c.owner, k, t)).nonEmpty
    }
    if(done) {
      ch.city(c.id)(x => x.copy(queue = x.queue.drop(1), production = left))
      ch.emit(Event.Made(c.id, p.id))
    } else ch.city(c.id)(_.copy(production = p.cost))
  }
}
