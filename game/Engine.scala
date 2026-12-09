package kindlemark.game

/** The one way to change a game: a command of a player either makes another
  * state, or is refused, and then nothing has happened.
  */
object Engine {
  def run(s: State, by: PlayerId, command: Command): Either[Refusal, Outcome] = refusal(s, by, command) match {
    case Some(r) => Left(r)
    case None =>
      val ch = new Change(s)
      carryOut(ch, by, command)
      // Whatever it was, it may have changed what there is light for, and who sees what.
      ch.state.living.foreach(p => ch.look(p.id))
      Right(ch.outcome)
  }

  /** Why a command would be refused, if it would: for buttons, and what they say. */
  def refusal(s: State, by: PlayerId, command: Command): Option[Refusal] =
    if(s.ending.nonEmpty) Some(Refusal("The game is over."))
    else if(s.active != by) Some(Refusal("It is not your turn."))
    else command match {
      case Command.EndTurn => None
      case c: Command.Move => ofTroop(s, by, c.troop)(t => move(s, t, c.to))
      case c: Command.Attack => ofTroop(s, by, c.troop)(t => onMap(s, c.target).orElse(Battle.refusal(s, t, c.target)))
      case c: Command.Found => ofTroop(s, by, c.troop)(found(s, _))
      case c: Command.Improve => ofTroop(s, by, c.troop)(t => improve(s, t, c.improvement))
      case c: Command.Fortify => ofTroop(s, by, c.troop)(t => unless(s.kind(t).isSoldier, "Only soldiers dig in."))
      case c: Command.Sleep => ofTroop(s, by, c.troop)(_ => None)
      case c: Command.Wake => ofTroop(s, by, c.troop)(t => unless(t.order.nonEmpty || t.auto, "They are awake."))
      case c: Command.Automate => ofTroop(s, by, c.troop)(t =>
        if(t.auto) Some(Refusal("They do so already."))
        else unless(s.kind(t).builds || s.kind(t).explores, "They need to be told what to do."))
      case c: Command.Skip => ofTroop(s, by,
          c.troop)(t => unless(t.moves > 0, "They have done what they can this turn."))
      case c: Command.Disband => ofTroop(s, by, c.troop)(_ => None)
      case c: Command.Enqueue => ofCity(s, by,
          c.city)(x => s.rules.product(c.product).fold(Option(Refusal("There is no such thing.")))(Cities.refusal(s, x,
          _)))
      case c: Command.Dequeue => ofCity(s, by,
          c.city)(x => unless(x.queue.indices.contains(c.index), "That is not in the queue."))
      case c: Command.Rush => ofCity(s, by, c.city)(rush(s, _))
      case c: Command.SetFocus => ofCity(s, by, c.city)(_ => None)
      case c: Command.Rename => ofCity(s, by,
          c.city)(_ => unless(c.name.trim.nonEmpty && c.name.length <= 24, "A name has from 1 to 24 letters."))
      case c: Command.Research => research(s, by, c.tech)
      case c: Command.DeclareWar => Diplomacy.war(s, by, c.on)
      case c: Command.Propose => Diplomacy.propose(s, by, c.to, c.treaty)
      case c: Command.Reply => unless(s.offers.contains(Offer(c.from, by, c.treaty)), "Nobody offers that now.")
    }

  private def unless(holds: Boolean, reason: String): Option[Refusal] = if(holds) None else Some(Refusal(reason))
  private def onMap(s: State, t: Tile): Option[Refusal] = unless((t: Int) >= 0 && (t: Int) < s.grid.size,
      "There is nothing there.")
  private def ofTroop(s: State, by: PlayerId, id: TroopId)(f: Troop => Option[Refusal]): Option[Refusal] =
    s.troops.get(id).filter(_.owner == by).fold(Option(Refusal("They are not yours.")))(f)
  private def ofCity(s: State, by: PlayerId, id: CityId)(f: City => Option[Refusal]): Option[Refusal] =
    s.cities.get(id).filter(_.owner == by).fold(Option(Refusal("It is not your city.")))(f)

  private def move(s: State, t: Troop, to: Tile): Option[Refusal] = onMap(s, to).orElse(
    if(t.moves <= 0) Some(Refusal("They have done what they can this turn."))
    else unless(Movement.path(s, t, to).nonEmpty, "There is no way there."))

  /** Cities are this far from each other, at least. */
  val Apart = 4
  private def found(s: State, t: Troop): Option[Refusal] =
    if(!s.kind(t).founds) Some(Refusal("They do not found cities."))
    else if(t.moves <= 0) Some(Refusal("They have done what they can this turn."))
    else siteRefusal(s, t.owner, t.tile)
  /** Why no city can be founded on a tile. */
  def siteRefusal(s: State, by: PlayerId, t: Tile): Option[Refusal] =
    if(!s.isLand(t)) Some(Refusal("Cities are founded on land."))
    else if(s.ownerAt(t).exists(_ != by)) Some(Refusal("That land is not ours."))
    else unless(s.cities.valuesIterator.forall(c => s.grid.distance(c.tile, t) >= Apart),
        s"Cities are at least $Apart tiles apart.")

  private def improve(s: State, t: Troop, id: String): Option[Refusal] =
    if(!s.kind(t).builds) Some(Refusal("They do not improve land."))
    else if(t.moves <= 0) Some(Refusal("They have done what they can this turn."))
    else s.rules.improvements.find(_.id == id).fold(Option(Refusal("There is no such thing.")))(landRefusal(s, t.owner,
        t.tile, _))
  /** Why land cannot be improved in a way. */
  def landRefusal(s: State, by: PlayerId, t: Tile, i: Improvement): Option[Refusal] = {
    val ours = s.ownerAt(t).contains(by)
    // A lamp post may stand just outside of our land, which is how it grows.
    val beside = i.light > 0 && s.ownerAt(t).isEmpty && s.grid.neighbors(t).exists(n => s.ownerAt(n).contains(by))
    if(i.tech.exists(x => !s.player(by).techs(x))) Some(Refusal(s"Needs ${s.rules.tech(i.tech.get).name}."))
    else if(s.cityAt(t).nonEmpty) Some(Refusal("There is a city there."))
    else if(s.improvements.get(t).contains(i.id)) Some(Refusal("That has been done here."))
    else if(!ours && !beside) Some(Refusal("That land is not ours."))
    else if(!i.terrains(s.terrain(t).id) ||
        !s.cover(t).fold(i.bare)(c => i.covers(c.id))) Some(Refusal(s"No ${i.name.toLowerCase} can be made here."))
    else None
  }
  private def rush(s: State, c: City): Option[Refusal] = Cities.rushCost(s, c) match {
    case None => Some(Refusal("Nothing is being made."))
    case Some(cost) => unless(s.player(c.owner).gold >= cost, s"That costs $cost gold.")
  }
  private def research(s: State, by: PlayerId, id: String): Option[Refusal] =
    s.rules.techs.find(_.id == id) match {
      case None => Some(Refusal("There is no such thing."))
      case Some(t) =>
        val known = s.player(by).techs
        if(known(id)) Some(Refusal("That is known."))
        else unless(t.after.forall(known),
            s"Needs ${t.after.filterNot(known).map(s.rules.tech(_).name).mkString(" and ")}.")
    }

  private def carryOut(ch: Change, by: PlayerId, command: Command): Unit = command match {
    case Command.Move(id, to) =>
      val way = Movement.path(ch.state, ch.state.troops(id), to).get
      val _ = Movement.follow(ch, id, way)
      ch.troop(id)(t => t.copy(order = if(t.tile == to) None else Some(Order.Goto(to))))
    case Command.Attack(id, t) => Battle.fight(ch, id, t)
    case Command.Found(id) => Turns.found(ch, id)
    case Command.Improve(id, i) => ch.troop(id)(_.copy(order = Some(Order.Improving(i,
        ch.state.rules.improvement(i).turns)), moves = 0))
    case Command.Fortify(id) => ch.troop(id)(_.copy(order = Some(Order.Fortified)))
    case Command.Sleep(id) => ch.troop(id)(_.copy(order = Some(Order.Asleep)))
    case Command.Wake(id) => ch.troop(id)(_.copy(order = None, auto = false))
    case Command.Automate(id) => ch.troop(id)(_.copy(order = None, auto = true))
    case Command.Skip(id) => ch.troop(id)(_.copy(moves = 0))
    case Command.Disband(id) => ch.remove(id)
    case Command.Enqueue(c, p) => ch.city(c)(x => x.copy(queue = x.queue :+ p))
    case Command.Dequeue(c, i) => ch.city(c)(x => x.copy(queue = x.queue.patch(i, Nil, 1)))
    case Command.Rush(c) =>
      val city = ch.state.cities(c)
      ch.player(by)(p => p.copy(gold = p.gold - Cities.rushCost(ch.state, city).get))
      Cities.make(ch, c, Math.max(0, ch.state.rules.product(city.queue.head).get.cost - city.production))
    case Command.SetFocus(c, f) => ch.city(c)(_.copy(focus = f))
    case Command.Rename(c, n) => ch.city(c)(_.copy(name = n.trim))
    case Command.Research(t) => ch.player(by)(_.copy(researching = Some(t)))
    case Command.DeclareWar(on) => Diplomacy.declare(ch, by, on)
    case Command.Propose(to, t) => Diplomacy.offer(ch, Offer(by, to, t))
    case Command.Reply(from, t, yes) => Diplomacy.reply(ch, Offer(from, by, t), yes)
    case Command.EndTurn => Turns.end(ch)
  }
}

private[game] object Diplomacy {
  val Truce = 10

  private def met(s: State, a: PlayerId, b: PlayerId): Option[Refusal] =
    if(a == b || !s.players.indices.contains(b: Int) || s.player(b).isDark || !s.player(b).alive ||
        !s.haveMet(a, b)) Some(Refusal("We do not know them.")) else None

  def war(s: State, by: PlayerId, on: PlayerId): Option[Refusal] = met(s, by, on).orElse {
    val r = s.relation(by, on).get
    if(r.war) Some(Refusal("We are at war."))
    else if(s.turn < r.truceUntil) Some(Refusal(s"There is a truce until turn ${r.truceUntil}."))
    else None
  }
  def declare(ch: Change, by: PlayerId, on: PlayerId): Unit = {
    ch.relate(by, on)(_.copy(war = true, trade = false))
    ch.set(s => s.copy(offers = s.offers.filterNot(o => Set(o.from, o.to) == Set(by, on))))
    ch.emit(Event.WarDeclared(by, on))
  }
  def propose(s: State, by: PlayerId, to: PlayerId, t: Treaty): Option[Refusal] = met(s, by, to).orElse {
    val r = s.relation(by, to).get
    if(s.offers.contains(Offer(by, to, t))) Some(Refusal("They have yet to answer."))
    else t match {
      case Treaty.Peace => if(r.war) None else Some(Refusal("We are at peace."))
      case Treaty.Trade => if(r.war) Some(Refusal("We are at war.")) else if(r.trade) Some(Refusal("We trade already.")) else None
    }
  }
  def offer(ch: Change, o: Offer): Unit = {
    // Two who offer each other the same are agreed.
    if(ch.state.offers.contains(Offer(o.to, o.from, o.treaty))) reply(ch, Offer(o.to, o.from, o.treaty), yes = true)
    else {
      ch.set(s => s.copy(offers = s.offers :+ o))
      ch.emit(Event.Offered(o))
    }
  }
  def reply(ch: Change, o: Offer, yes: Boolean): Unit = {
    ch.set(s => s.copy(offers = s.offers.filterNot(_ == o)))
    if(!yes) ch.emit(Event.Declined(o))
    else {
      o.treaty match {
        case Treaty.Peace => ch.relate(o.from, o.to)(_.copy(war = false, truceUntil = ch.state.turn + Truce))
        case Treaty.Trade => ch.relate(o.from, o.to)(_.copy(trade = true))
      }
      ch.emit(Event.Agreed(o.from, o.to, o.treaty))
    }
  }
}
