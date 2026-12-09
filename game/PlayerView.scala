package kindlemark.game

/** A game as one player knows it. Rivals decide with nothing else, so they can
  * only go by what they have seen, and the interface shows no more than it.
  */
final class PlayerView(state: State, val me: PlayerId) {
  private val seen = state.visible(me)
  private val explored = state.player(me).explored
  private val all = state.player(me).isDark

  private[game] def isOf(s: State): Boolean = s eq state

  // ------------------------------------------------------------- the game

  def rules: Rules = state.rules
  def grid: Grid = state.grid
  def options: Options = state.options
  def turn: Int = state.turn
  def isNight: Boolean = state.isNight
  def player: Player = state.player(me)
  def isActive: Boolean = state.active == me && state.ending.isEmpty
  def ending: Option[Ending] = state.ending

  // ------------------------------------------------------------- the land

  def knows(t: Tile): Boolean = all || explored(t)
  def sees(t: Tile): Boolean = seen(t)
  def terrain(t: Tile): Option[Terrain] = if(knows(t)) Some(state.terrain(t)) else None
  def cover(t: Tile): Option[Cover] = if(knows(t)) state.cover(t) else None
  def resource(t: Tile): Option[Resource] = if(knows(t)) state.resource(t) else None
  def yields(t: Tile): Yields = if(knows(t)) CityAccount.tileYields(state, t) else Yields.none
  def improvement(t: Tile): Option[Improvement] = if(knows(t)) state.improvement(t) else None
  def isLit(t: Tile): Boolean = knows(t) && state.light.isLit(t)
  def ownerAt(t: Tile): Option[PlayerId] = if(knows(t)) state.ownerAt(t) else None
  def stepCost(t: Tile): Int = if(knows(t)) Movement.stepCost(state, t) else 1
  def troopsAt(t: Tile): Vector[Troop] = if(sees(t)) state.troopsAt(t) else Vector.empty
  def cityAt(t: Tile): Option[City] = if(knows(t)) state.cityAt(t) else None
  def improvementsAt(t: Tile): Vector[Improvement] =
    if(!knows(t)) Vector.empty else rules.improvements.filter(i => Engine.landRefusal(state, me, t, i).isEmpty)
  def canFoundAt(t: Tile): Boolean = knows(t) && Engine.siteRefusal(state, me, t).isEmpty
  /** Good places for a city around one, the best first. */
  def sites(from: Tile): Vector[Tile] = Ai.sites(this, from)

  // --------------------------------------------------------------- troops

  def kind(t: Troop): TroopKind = state.kind(t)
  def myTroops: Vector[Troop] = state.troopsOf(me)
  def troop(id: TroopId): Option[Troop] = state.troops.get(id).filter(t => t.owner == me || sees(t.tile))
  def troopsSeen: Iterator[Troop] = state.troops.valuesIterator.filter(t => t.owner == me || seen(t.tile))
  def foesSeen: Vector[Troop] =
    state.troops.valuesIterator.filter(t => seen(t.tile) && state.atWar(t.owner, me)).toVector
  def forecast(t: Troop, at: Tile): Option[Forecast] = Battle.forecast(state, t, at)
  def path(t: Troop, to: Tile): Option[Vector[Tile]] = Movement.path(state, t, to)
  def reach(t: Troop): Map[Tile, Int] = Movement.reach(state, t)

  // --------------------------------------------------------------- cities

  def myCities: Vector[City] = state.citiesOf(me)
  def city(id: CityId): Option[City] = state.cities.get(id).filter(c => c.owner == me || knows(c.tile))
  def citiesKnown: Vector[City] =
    state.cities.valuesIterator.filter(c => c.owner != me && knows(c.tile)).toVector
  def account(c: City): CityAccount = state.account(c.id)
  def lampRadius(c: City): Int = state.lampRadius(c)
  def rushCost(c: City): Option[Int] = Cities.rushCost(state, c)
  /** What a city could make now. */
  def products(c: City): Vector[Product] =
    (rules.buildings ++ rules.troops).filter(p => Cities.refusal(state, c, p).isEmpty)

  // -------------------------------------------------------------- nations

  /** The players one has met. */
  def met: Vector[PlayerId] = state.living.map(_.id).filter(o => o != me && state.haveMet(me, o))
  def isDark(o: PlayerId): Boolean = state.player(o).isDark
  /** The nation that a player leads. Nobody leads the dark. */
  def nation(o: PlayerId): Option[Nation] = state.nation(o)
  /** Its place among nations, for its pictures. */
  def nationIndex(o: PlayerId): Option[Int] = state.player(o).nation
  def relation(o: PlayerId): Option[Relation] = state.relation(me, o)
  def atWar(o: PlayerId): Boolean = state.atWar(me, o)
  /** How two others stand with each other, if one knows both. */
  def relationOf(a: PlayerId, b: PlayerId): Option[Relation] =
    if((a == me || state.haveMet(me, a)) && (b == me || state.haveMet(me, b))) state.relation(a, b) else None
  def score(o: PlayerId): Int = state.score(o)
  def offers: Vector[Offer] = state.offers.filter(_.to == me)
  def hasOffered(o: PlayerId, t: Treaty): Boolean = state.offers.contains(Offer(me, o, t))
  def balance: Int = Turns.balance(state, me)
  def sciencePerTurn: Int = myCities.map(c => account(c).total.science).sum
  def techs: Vector[Tech] = rules.techs.filter(t => refusal(Command.Research(t.id)).isEmpty)
  /** Everyone there was, once the game is over. */
  def everyone: Vector[PlayerId] = if(ending.isEmpty) me +: met else state.nations.map(_.id)

  // -------------------------------------------------------------- commands

  def refusal(c: Command): Option[Refusal] = Engine.refusal(state, me, c)
  def allows(c: Command): Boolean = refusal(c).isEmpty
}
