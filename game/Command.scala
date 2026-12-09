package kindlemark.game

/** All that a player can do. Nothing else changes a game, whoever plays. */
enum Command {
  case Move(troop: TroopId, to: Tile)
  case Attack(troop: TroopId, target: Tile)
  case Found(troop: TroopId)
  case Improve(troop: TroopId, improvement: String)
  case Fortify(troop: TroopId)
  case Sleep(troop: TroopId)
  case Wake(troop: TroopId)
  /** Has workers work, or scouts explore, by themselves. */
  case Automate(troop: TroopId)
  /** Does nothing more this turn. */
  case Skip(troop: TroopId)
  case Disband(troop: TroopId)
  case Enqueue(city: CityId, product: String)
  case Dequeue(city: CityId, index: Int)
  case Rush(city: CityId)
  case SetFocus(city: CityId, focus: Focus)
  case Rename(city: CityId, name: String)
  case Research(tech: String)
  case DeclareWar(on: PlayerId)
  case Propose(to: PlayerId, treaty: Treaty)
  case Reply(from: PlayerId, treaty: Treaty, accept: Boolean)
  case EndTurn
}

/** Why something cannot be done, for whoever tried to. */
final case class Refusal(reason: String)

/** What has happened, for those who watch. */
enum Event {
  case Moved(troop: TroopId, path: Vector[Tile])
  case Fought(by: TroopId, on: Option[TroopId], from: Tile, to: Tile, ranged: Boolean, dealt: Int, taken: Int)
  case Fell(troop: TroopId, tile: Tile)
  case Captured(troop: TroopId, by: PlayerId)
  case Founded(city: CityId)
  case Taken(city: CityId, from: PlayerId, by: PlayerId)
  case Ravaged(city: CityId)
  case Grew(city: CityId)
  case Starved(city: CityId)
  case Made(city: CityId, product: String)
  case Improved(tile: Tile, improvement: String)
  case Discovered(player: PlayerId, tech: String)
  case Arrived(troop: TroopId, tile: Tile)
  case Met(a: PlayerId, b: PlayerId)
  case WarDeclared(by: PlayerId, on: PlayerId)
  case Agreed(a: PlayerId, b: PlayerId, treaty: Treaty)
  case Offered(offer: Offer)
  case Declined(offer: Offer)
  case Broke(player: PlayerId, troop: TroopId)
  case Perished(player: PlayerId)
  case NightFell(turn: Int)
  case DayBroke(turn: Int)
  case TurnBegan(player: PlayerId)
  case Ended(ending: Ending)
}

/** What came of a command. */
final case class Outcome(state: State, events: Vector[Event])

/** A game in the middle of a change. It only exists while a command is carried out. */
private[game] final class Change(start: State) {
  private var now = start
  private val out = Vector.newBuilder[Event]
  val dice = new Dice(start.seed)

  def state: State = now
  def set(f: State => State): Unit = now = f(now)
  def emit(e: Event): Unit = out += e
  def outcome: Outcome = Outcome(now.copy(seed = dice.seed), out.result())

  def city(id: CityId)(f: City => City): Unit = set(s => s.copy(cities = s.cities.updated(id, f(s.cities(id)))))
  def troop(id: TroopId)(f: Troop => Troop): Unit = set(s => s.copy(troops = s.troops.updated(id, f(s.troops(id)))))
  def player(id: PlayerId)(f: Player => Player): Unit = set(s => s.copy(players = s.players.updated(id,
      f(s.players(id)))))
  def relate(a: PlayerId, b: PlayerId)(f: Relation => Relation): Unit =
    set(s => s.copy(relations = s.relations.updated(State.pair(a, b), f(s.relation(a, b).getOrElse(Relation())))))

  def takeId(): Int = { val id = now.nextId; set(_.copy(nextId = id + 1)); id }
  def add(owner: PlayerId, kind: TroopKind, tile: Tile): TroopId = {
    val id = TroopId(takeId())
    set(s => s.copy(troops = s.troops.updated(id, Troop(id, owner, kind.id, tile, kind.moves))))
    look(owner)
    emit(Event.Arrived(id, tile))
    id
  }
  def remove(id: TroopId): Unit = set(s => s.copy(troops = s.troops - id))
  def end(winner: PlayerId, by: Victory): Unit = if(now.ending.isEmpty) {
    val e = Ending(winner, by)
    set(_.copy(ending = Some(e)))
    emit(Event.Ended(e))
  }

  /** Remembers what a player has come to see, and who. */
  def look(p: PlayerId): Unit = if(!now.player(p).isDark) {
    val seen = now.visible(p)
    if(!seen.subsetOf(now.player(p).explored)) player(p)(x => x.copy(explored = x.explored | seen))
    val others = (now.troops.valuesIterator.filter(t => seen(t.tile)).map(_.owner) ++
        now.cities.valuesIterator.filter(c => seen(c.tile)).map(_.owner)).toSet
    others.toVector.sortBy(o => o: Int).foreach { o =>
      if(o != p && !now.player(o).isDark && !now.haveMet(p, o)) {
        relate(p, o)(identity)
        emit(Event.Met(p, o))
      }
    }
  }
}
