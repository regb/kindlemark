package kindlemark.game

private[game] object Turns {
  def found(ch: Change, id: TroopId): Unit = {
    val t = ch.state.troops(id)
    val p = ch.state.player(t.owner)
    val names = ch.state.rules.nations(p.nation.get).cities
    val name = names(p.founded % names.size) + (if(p.founded < names.size) "" else s" ${p.founded / names.size + 1}")
    val city = CityId(ch.takeId())
    ch.remove(id)
    ch.set(s => s.copy(cities = s.cities.updated(city,
        City(city, t.owner, if(p.founded == 0) Some(t.owner) else None, name, t.tile)),
        improvements = s.improvements - t.tile))
    ch.player(t.owner)(x => x.copy(founded = x.founded + 1))
    ch.emit(Event.Founded(city))
    ch.look(t.owner)
  }

  /** Ends the turn of whoever has it, and begins that of the next. */
  def end(ch: Change): Unit = {
    val by = ch.state.active
    rest(ch, by)
    ch.state.nations.foreach(p => checkLife(ch, p.id))
    val after = ch.state.players.indices.drop((by: Int) + 1).map(PlayerId(_)).find(p => ch.state.player(p).alive)
    after match {
      case Some(next) => ch.set(_.copy(active = next))
      case None =>
        ch.set(s => s.copy(turn = s.turn + 1, active = s.players.find(_.alive).get.id))
        val s = ch.state
        if(s.isNight && !Clock.isNight(s.turn - 1)) ch.emit(Event.NightFell(s.turn))
        if(!s.isNight && Clock.isNight(s.turn - 1)) ch.emit(Event.DayBroke(s.turn))
        if(s.turn > s.options.turns) ch.end(s.living.maxBy(p => (s.score(p.id), -(p.id: Int))).id, Victory.Score)
    }
    if(ch.state.ending.isEmpty) begin(ch, ch.state.active)
  }

  /** Those who have not moved or fought heal, and dig in if they were told to. */
  private def rest(ch: Change, p: PlayerId): Unit = ch.state.troopsOf(p).foreach { t =>
    val still = !t.acted && t.moves == ch.state.kind(t).moves
    val inCity = ch.state.cityAt(t.tile).exists(_.owner == p)
    val lit = ch.state.light.isLit(t.tile)
    val heal = if(!still || (!lit && !ch.state.player(p).isDark)) 0 else if(inCity) 20 else 10
    ch.troop(t.id)(x => x.copy(health = Math.min(100, x.health + heal),
        dug = if(x.order.contains(Order.Fortified) && still) Math.min(3, x.dug + 1) else x.dug))
  }

  private def begin(ch: Change, p: PlayerId): Unit = {
    ch.emit(Event.TurnBegan(p))
    if(ch.state.player(p).isDark) Dark.begin(ch)
    else {
      ch.state.citiesOf(p).foreach(c => Cities.turn(ch, c.id))
      learn(ch, p)
      pay(ch, p)
    }
    ch.state.troopsOf(p).foreach(t => ch.troop(t.id)(_.copy(moves = ch.state.kind(t).moves, acted = false)))
    ch.state.troopsOf(p).foreach(t => ch.state.troops.get(t.id).foreach(continue(ch, _)))
    ch.look(p)
  }

  /** Those with an order go on with it, unless a foe has come close. */
  private def continue(ch: Change, t: Troop): Unit = t.order match {
    case Some(Order.Improving(id, left)) =>
      if(Engine.landRefusal(ch.state, t.owner, t.tile,
          ch.state.rules.improvement(id)).nonEmpty) ch.troop(t.id)(_.copy(order = None))
      else if(left > 1) ch.troop(t.id)(_.copy(order = Some(Order.Improving(id, left - 1)), moves = 0))
      else {
        ch.troop(t.id)(_.copy(order = None))
        ch.set(s => s.copy(improvements = s.improvements.updated(t.tile, id)))
        ch.emit(Event.Improved(t.tile, id))
      }
    case Some(Order.Goto(to)) =>
      val way = Movement.path(ch.state, t, to)
      val went = way.exists(Movement.follow(ch, t.id, _))
      ch.troop(t.id)(x => x.copy(order = if(!went || x.tile == to) None else Some(Order.Goto(to))))
    case Some(Order.Asleep) if threatened(ch.state, t) => ch.troop(t.id)(_.copy(order = None))
    case _ => ()
  }
  private def threatened(s: State, t: Troop): Boolean =
    s.grid.within(t.tile, 2).exists(n => s.visible(t.owner)(n) && s.troopsAt(n).exists(x => s.atWar(x.owner, t.owner)))

  private def learn(ch: Change, p: PlayerId): Unit = {
    val made = ch.state.citiesOf(p).map(c => ch.state.account(c.id).total.science).sum
    val player = ch.state.player(p)
    player.researching match {
      case None => ch.player(p)(x => x.copy(science = Math.min(30, x.science + made)))
      case Some(id) =>
        val cost = ch.state.rules.tech(id).cost
        val sum = player.science + made
        if(sum < cost) ch.player(p)(_.copy(science = sum))
        else {
          ch.player(p)(x => x.copy(science = sum - cost, techs = x.techs + id, researching = None))
          ch.emit(Event.Discovered(p, id))
        }
    }
  }

  /** What a player makes and pays in gold each turn. */
  def balance(s: State, p: PlayerId): Int = {
    val cities = s.citiesOf(p)
    val made = cities.map(c => s.account(c.id).total.gold).sum
    val buildings = cities.map(_.buildings.size).sum
    val soldiers = s.troopsOf(p).count(t => s.kind(t).isSoldier)
    made - buildings - Math.max(0, soldiers - 2 - cities.size)
  }
  private def pay(ch: Change, p: PlayerId): Unit = {
    val gold = ch.state.player(p).gold + balance(ch.state, p)
    ch.player(p)(_.copy(gold = Math.max(0, gold)))
    // Who is not paid goes home.
    if(gold < 0) ch.state.troopsOf(p).filter(t => ch.state.kind(t).isSoldier).lastOption.foreach { t =>
      ch.remove(t.id)
      ch.emit(Event.Broke(p, t.id))
    }
  }

  /** Who has neither cities nor settlers is no more. */
  def checkLife(ch: Change, p: PlayerId): Unit = {
    val s = ch.state
    if(!s.player(p).isDark && s.player(p).alive && s.citiesOf(p).isEmpty &&
        !s.troopsOf(p).exists(t => s.kind(t).founds)) {
      s.troopsOf(p).foreach(t => ch.remove(t.id))
      ch.player(p)(_.copy(alive = false))
      ch.set(x => x.copy(offers = x.offers.filterNot(o => o.from == p || o.to == p)))
      ch.emit(Event.Perished(p))
      if(ch.state.living.size == 1) ch.end(ch.state.living.head.id, Victory.Conquest)
    }
  }
}

/** What lives where there is no light. */
private[game] object Dark {
  def begin(ch: Change): Unit = {
    if(!ch.state.isNight) burn(ch)
    else spawn(ch)
  }
  /** By day, light hurts it. */
  private def burn(ch: Change): Unit = ch.state.troopsOf(ch.state.dark.id).foreach { t =>
    val by = if(ch.state.light.isLit(t.tile)) 50 else 15
    if(t.health > by) ch.troop(t.id)(_.copy(health = t.health - by))
    else {
      ch.remove(t.id)
      ch.emit(Event.Fell(t.id, t.tile))
    }
  }
  private def spawn(ch: Change): Unit = {
    val s = ch.state
    val night = Clock.nights(s.turn)
    val most = s.cities.size * Math.min(3, 1 + night / 2)
    val missing = Math.max(0, most - s.troopsOf(s.dark.id).size)
    val places = s.grid.tiles.filter { t =>
      s.isLand(t) && !s.light.isLit(t) && s.troopsAt(t).isEmpty && s.cityAt(t).isEmpty &&
        s.grid.within(t, 2).forall(n => !s.light.isLit(n)) &&
            s.cities.valuesIterator.exists(c => s.grid.distance(c.tile, t) <= 8)
    }.toVector
    val kinds = s.rules.troops.filter(_.dark).take(1 + night)
    ch.dice.shuffled(places).take(Math.min(missing, 1 + s.cities.size / 2)).foreach { t => val _ = ch.add(s.dark.id,
        ch.dice.pick(kinds), t) }
  }
}
