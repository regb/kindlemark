package kindlemark.game

/** What a player does who is not a person: one command at a time, from what that
  * player knows. The same view always gets the same answer.
  */
object Ai {
  def next(v: PlayerView): Command = if(v.player.isDark) ofDark(v) else {
    val steps = Iterator[() => Option[Command]](() => answer(v), () => study(v), () => produce(v), () => rush(v),
        () => treat(v), () => order(v))
    steps.flatMap(_()).nextOption().getOrElse(Command.EndTurn)
  }

  // ------------------------------------------------------------------ realm

  private def answer(v: PlayerView): Option[Command] = v.offers.headOption.map { o =>
    val accept = o.treaty match {
      case Treaty.Trade => true
      case Treaty.Peace => soldiers(v).size < 3 + v.myCities.size * 2 || v.turn % 3 == 0
    }
    Command.Reply(o.from, o.treaty, accept)
  }

  private val wishes = Vector("storage", "lamps", "mining", "archery", "writing", "bronze", "masonry", "currency",
      "irrigation", "iron", "schools", "riding", "optics", "powder", "sailing", "sunstone")
  private def study(v: PlayerView): Option[Command] =
    if(v.player.researching.nonEmpty) None
    else v.techs.minByOption(t => (wishes.indexOf(t.id), t.cost)).map(t => Command.Research(t.id))

  private def produce(v: PlayerView): Option[Command] = v.myCities.find(_.queue.isEmpty).flatMap { c =>
    val can = v.products(c)
    val kinds = can.collect { case k: TroopKind => k }
    val buildings = can.collect { case b: Building => b }
    val mine = v.myTroops
    val coming = v.myCities.flatMap(_.queue)
    def having(p: TroopKind => Boolean): Int = mine.count(t => p(v.kind(t))) +
        coming.count(id => v.rules.product(id).exists { case k: TroopKind => p(k); case _ => false })
    val cities = v.myCities.size
    val guards = having(k => k.isSoldier && !k.explores)
    def fighter: Option[TroopKind] = kinds.filter(k => k.isSoldier && !k.water &&
        !k.explores).maxByOption(k => (k.strength * 100 / k.cost + k.strength * 4, -k.cost))
    val threatened = v.foesSeen.exists(f => v.grid.distance(f.tile, c.tile) <= 4)
    val atWar = v.met.exists(v.atWar)
    val want: Option[Product] =
      if(guards < cities || ((threatened || atWar) && guards < cities * 2 + 1)) fighter
      else if(v.turn < 30 && having(_.explores) == 0) kinds.find(_.explores)
      else if(having(_.builds) < (cities + 1) / 2 + 1 && having(_.builds) < 5) kinds.find(_.builds)
      else if(cities + having(_.founds) < 6 && having(_.founds) < 2 && c.population >= 2 &&
          site(v, c.tile).nonEmpty) kinds.find(_.founds)
      else buildings.minByOption(b => (if(b.unique) b.cost * 2 else b.cost) - (if(b.wins) 1000 else 0))
        .filter(_ => guards >= (if(atWar) cities * 2 else cities + v.turn / 40)).orElse(fighter)
    want.orElse(buildings.headOption).orElse(fighter).map(p => Command.Enqueue(c.id, p.id))
  }

  private def rush(v: PlayerView): Option[Command] =
    if(v.player.gold < 90) None
    else v.myCities.filter(c => v.rushCost(c).exists(_ <= v.player.gold - 30)).minByOption(c => v.rushCost(c)).map(c => Command.Rush(c.id))

  /** Speaks with each neighbor now and then. */
  private def treat(v: PlayerView): Option[Command] = v.met.iterator.filter(o => v.turn % 9 == (o +
      v.me) % 9).flatMap { o =>
    val ours = soldiers(v).size
    val near = v.citiesKnown.exists(c => c.owner == o && v.myCities.exists(m => v.grid.distance(m.tile, c.tile) <= 9))
    // Some are bolder than others, and nobody fights two wars at once for choice.
      val bold = (v.me * 7 + o * 3 + v.options.seed % 5).toInt % 3
      val eager = v.turn > 40 && near && bold != 0 && !v.met.exists(v.atWar) &&
        ours >= v.myCities.size + 3 - bold && (v.turn / 9 + v.me) % 3 == 0
    val commands =
      if(v.atWar(o)) Vector(Command.Propose(o, Treaty.Peace)).filter(_ => ours < 3 + v.myCities.size)
      else if(eager) Vector(Command.DeclareWar(o))
      else Vector(Command.Propose(o, Treaty.Trade))
    commands.filter(v.allows)
  }.nextOption()

  // ----------------------------------------------------------------- troops

  private def soldiers(v: PlayerView): Vector[Troop] = v.myTroops.filter(t => v.kind(t).isSoldier && !v.kind(t).water &&
      !v.kind(t).explores)

  private def order(v: PlayerView): Option[Command] =
    v.myTroops.iterator.filter(t => t.moves > 0).flatMap(t => command(v, t)).nextOption()

  private def command(v: PlayerView, t: Troop): Option[Command] = {
    val k = v.kind(t)
    // Those who are busy stay so, unless there is a fight.
    val fight = if(k.isSoldier) strike(v, t) else None
    fight.orElse(if(t.order.nonEmpty) None else {
      val c = if(k.founds) settle(v, t) else if(k.isSoldier && !k.explores && !k.water) march(v, t) else errand(v, t)
      c.filter(v.allows).orElse(Some(if(k.isSoldier) Command.Fortify(t.id) else Command.Skip(t.id)))
    })
  }

  /** What someone who goes about their work by themselves does next. */
  def errand(v: PlayerView, t: Troop): Option[Command] = {
    val k = v.kind(t)
    (if(k.builds) improve(v, t) else if(k.explores) explore(v, t) else None).filter(v.allows)
  }

  private def strike(v: PlayerView, t: Troop): Option[Command] = {
    if(t.acted) None
    else v.grid.within(t.tile, v.kind(t).range).flatMap(n => v.forecast(t, n).map(n -> _))
      .filter { case (n, f) =>
        // Walls only fall to many, who do not count what each of them suffers.
        val storming = v.cityAt(n).nonEmpty && t.health >= 50 && near(v, n) >= 3
        f.taken < t.health && f.dealt * (if(storming) 20 else 10) >= f.taken * 9
      }
      .maxByOption { case (n, f) => (f.dealt - f.taken, -(n: Int)) }
      .map { case (n, _) => Command.Attack(t.id, n) }
  }

  private def near(v: PlayerView, at: Tile): Int =
    soldiers(v).count(o => v.grid.distance(o.tile, at) <= 2)

  /** Good places for a city that are known, not too far from somewhere, the best first. */
  def sites(v: PlayerView, from: Tile): Vector[Tile] =
    v.grid.within(from, 9).filter(v.canFoundAt)
      .filterNot(t => v.foesSeen.exists(f => v.grid.distance(f.tile, t) <= 2))
      .map(t => t -> (land(v, t) - v.grid.distance(from, t) * 5))
      .filter(_._2 >= 40).sortBy { case (t, n) => (-n, t: Int) }.map(_._1)
  private def site(v: PlayerView, from: Tile): Option[Tile] = sites(v, from).headOption
  /** What the land around a place is worth. */
  private def land(v: PlayerView, t: Tile): Int = v.grid.within(t, 2).map { n =>
    val y = v.yields(n)
    y.food * 3 + y.production * 3 + y.science * 2 + y.gold
  }.sum

  private def settle(v: PlayerView, t: Troop): Option[Command] =
    if(v.myCities.isEmpty && v.allows(Command.Found(t.id))) {
      // The first city is not worth much of a walk.
      val better = v.grid.within(t.tile, 1).filter(n => v.canFoundAt(n) && v.allows(Command.Move(t.id, n)))
        .maxByOption(n => (v.grid.within(n, 2).map(x => v.yields(x).food).sum, -(n: Int)))
      better.filter(n => v.turn == 1 && v.grid.within(n, 2).map(x => v.yields(x).food).sum > v.grid.within(t.tile,
          2).map(x => v.yields(x).food).sum + 5)
        .map(Command.Move(t.id, _)).orElse(Some(Command.Found(t.id)))
    } else site(v, t.tile) match {
      case Some(at) if at == t.tile => Some(Command.Found(t.id))
      case Some(at) if v.allows(Command.Move(t.id, at)) => Some(Command.Move(t.id, at))
      case _ => Some(Command.Found(t.id)).filter(v.allows)
    }

  private def improve(v: PlayerView, t: Troop): Option[Command] = {
    val others = v.myTroops.filter(o => o.id != t.id &&
        v.kind(o).builds).flatMap(o => o.order match { case Some(Order.Goto(to)) => Vector(o.tile,
        to); case _ => Vector(o.tile) }).toSet
    val danger = v.foesSeen.map(_.tile)
    val worked = v.myCities.flatMap(v.account(_).worked).toSet
    def worth(at: Tile, i: Improvement): Int = {
      val y = i.yields
      val gain = y.food * 4 + y.production * 4 + y.science * 4 + y.gold * 2
      if(i.light > 0) newLand(v, at, i.light) * 3 else if(v.improvement(at).nonEmpty) 0 else gain * (if(worked(at)) 4 else 1)
    }
    val places = v.grid.within(t.tile, 8).filter(n => !others(n) && !danger.exists(d => v.grid.distance(d, n) <= 2))
    val best = places.flatMap(n => v.improvementsAt(n).map(i => (n, i,
        worth(n, i) * 10 - v.grid.distance(t.tile, n) * 12))).filter(x => worth(x._1, x._2) > 0)
      .maxByOption { case (n, i, w) => (w, -(n: Int), i.id) }
    best.flatMap { case (n, i, _) => Some(if(n == t.tile) Command.Improve(t.id, i.id) else Command.Move(t.id, n)) }
  }
  /** How much land worth having a lamp would bring. */
  private def newLand(v: PlayerView, at: Tile, radius: Int): Int =
    v.grid.within(at, radius).count(n => v.ownerAt(n).isEmpty && v.terrain(n).exists(x => !x.water && !x.blocked)) / 3

  private def explore(v: PlayerView, t: Troop): Option[Command] =
    v.grid.within(t.tile, 10).iterator.drop(1)
      .filter(n => v.knows(n) && v.grid.neighbors(n).exists(x => !v.knows(x)) &&
          !v.foesSeen.exists(f => v.grid.distance(f.tile, n) <= 2))
      .map(n => Command.Move(t.id, n)).find(v.allows).orElse(Some(Command.Sleep(t.id)))

  private def march(v: PlayerView, t: Troop): Option[Command] = {
    val mine = soldiers(v)
    def guards(c: City): Int = mine.count(o => o.id != t.id &&
        (o.tile == c.tile || o.order.contains(Order.Goto(c.tile))))
    val here = v.myCities.find(_.tile == t.tile)
    // Every city has someone in it.
    if(here.exists(c => guards(c) == 0)) Some(Command.Fortify(t.id))
    else {
      val bare = v.myCities.filter(c => guards(c) == 0).sortBy(c => (v.grid.distance(c.tile, t.tile),
          c.id: Int)).map(c => Command.Move(t.id, c.tile))
      val intruders = v.foesSeen.filter(f => v.myCities.exists(c => v.grid.distance(c.tile,
          f.tile) <= 3)).sortBy(f => (v.grid.distance(f.tile, t.tile), f.id: Int)).flatMap(f => beside(v, t, f.tile))
      val targets =
        if(t.health < 60) Vector.empty
        else v.citiesKnown.filter(c => v.atWar(c.owner)).sortBy(c => (v.grid.distance(c.tile, t.tile),
            c.id: Int)).take(1).flatMap(c => beside(v, t, c.tile))
      (bare ++ intruders ++ targets).find(v.allows)
    }
  }
  private def beside(v: PlayerView, t: Troop, at: Tile): Vector[Command] =
    if(v.grid.distance(t.tile, at) <= 1) Vector.empty
    else v.grid.neighbors(at).sortBy(n => (v.grid.distance(n, t.tile), n: Int)).take(3).map(Command.Move(t.id, _))

  // ------------------------------------------------------------------- dark

  private def ofDark(v: PlayerView): Command =
    v.myTroops.iterator.filter(_.moves > 0).map { t =>
      val prey = v.citiesKnown.minByOption(c => (v.grid.distance(c.tile, t.tile), c.id: Int)).map(_.tile)
      val fight = if(t.acted) None else v.grid.within(t.tile,
          v.kind(t).range).flatMap(n => v.forecast(t, n).map(n -> _))
        .filter(_._2.dealt >= 8).maxByOption { case (n, f) => (f.dealt, -(n: Int)) }.map { case (n,
            _) => Command.Attack(t.id, n) }
      val move =
        if(t.order.nonEmpty || !v.isNight) None
        else prey.toVector.flatMap(beside(v, t, _)).find(v.allows)
      fight.orElse(move).getOrElse(Command.Skip(t.id))
    }.nextOption().getOrElse(Command.EndTurn)
}
