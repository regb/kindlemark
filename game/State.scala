package kindlemark.game

import scala.collection.immutable.{BitSet, SortedMap, SortedSet}
import scala.collection.mutable

/** The land of a game, which never changes. */
final class Land(val grid: Grid, terrains: Vector[Byte], covers: Vector[Byte], resources: Vector[Byte]) {
  require(terrains.size == grid.size && covers.size == grid.size && resources.size == grid.size)

  def terrain(t: Tile): Int = terrains(t)
  def cover(t: Tile): Option[Int] = if(covers(t) < 0) None else Some(covers(t).toInt)
  def resource(t: Tile): Option[Int] = if(resources(t) < 0) None else Some(resources(t).toInt)
  private[game] def raw: (Vector[Byte], Vector[Byte], Vector[Byte]) = (terrains, covers, resources)

  // Light is worked out from few lamps for many tiles, and most of what happens
  // leaves lamps as they are. This is only a memory: it changes no answer.
  private val remembered = mutable.LinkedHashMap.empty[(Vector[Lamp], Boolean), Light]
  private[game] def light(lamps: Vector[Lamp], night: Boolean): Light =
    remembered.getOrElse((lamps, night), {
      val made = Light.of(grid, lamps, night)
      if(remembered.size >= 8) { val _ = remembered.remove(remembered.head._1) }
      remembered((lamps, night)) = made
      made
    })
}

/** Something that shines, and for whom. Carried lights claim no land. */
final case class Lamp(tile: Tile, radius: Int, dimmed: Int, owner: PlayerId, city: Option[CityId])

/** Where there is light now, and whose land it is, which the night does not change. */
final class Light private(lit: Array[Boolean], owner: Array[Int], city: Array[Int]) {
  def isLit(t: Tile): Boolean = lit(t)
  def ownerAt(t: Tile): Option[PlayerId] = if(owner(t) < 0) None else Some(PlayerId(owner(t)))
  def cityAt(t: Tile): Option[CityId] = if(city(t) < 0) None else Some(CityId(city(t)))
}
object Light {
  private[game] def of(grid: Grid, lamps: Vector[Lamp], night: Boolean): Light = {
    val lit = new Array[Boolean](grid.size)
    val owner = Array.fill(grid.size)(-1)
    val city = Array.fill(grid.size)(-1)
    val near = Array.fill(grid.size)(Int.MaxValue)
    lamps.foreach { lamp =>
      grid.within(lamp.tile, if(night) lamp.dimmed else lamp.radius).foreach(t => lit(t) = true)
      // The closest lamp claims a tile; of two as close, the older one.
      lamp.city.foreach(c => grid.within(lamp.tile, lamp.radius).foreach { t =>
        val d = grid.distance(t, lamp.tile)
        if(d < near(t)) {
          near(t) = d
          owner(t) = lamp.owner
          city(t) = c
        }
      })
    }
    new Light(lit, owner, city)
  }
}

/** Days and nights. */
object Clock {
  val Day = 10
  val Night = 4
  def isNight(turn: Int): Boolean = (turn - 1) % (Day + Night) >= Day
  /** Turns until it changes. */
  def left(turn: Int): Int = { val at = (turn - 1) % (Day + Night); if(at < Day) Day - at else Day + Night - at }
  /** How many nights have begun. */
  def nights(turn: Int): Int = (turn - 1 + Night) / (Day + Night)
}

enum Focus { case Balanced, Food, Production, Science, Gold }

final case class City(
    id: CityId, owner: PlayerId, capitalOf: Option[PlayerId], name: String, tile: Tile, population: Int = 1,
        food: Int = 0, production: Int = 0,
    queue: Vector[String] = Vector.empty, buildings: SortedSet[String] = SortedSet.empty, focus: Focus = Focus.Balanced,
        health: Int = 100
) {
  def growsAt: Int = 8 + 4 * population
}

enum Order {
  case Goto(to: Tile)
  case Fortified
  case Asleep
  case Improving(improvement: String, turnsLeft: Int)
}

final case class Troop(
    id: TroopId, owner: PlayerId, kind: String, tile: Tile, moves: Int, health: Int = 100, acted: Boolean = false,
    order: Option[Order] = None, dug: Int = 0,
    /** Goes about what it is for without being told. */
    auto: Boolean = false
)

final case class Player(
    id: PlayerId, nation: Option[Int], human: Boolean, gold: Int = 0, science: Int = 0,
        techs: SortedSet[String] = SortedSet.empty,
    researching: Option[String] = None, explored: BitSet = BitSet.empty, founded: Int = 0, alive: Boolean = true
) {
  def isDark: Boolean = nation.isEmpty
}

/** How two who have met stand with each other. */
final case class Relation(war: Boolean = false, trade: Boolean = false, truceUntil: Int = 0)

enum Treaty { case Peace, Trade }
final case class Offer(from: PlayerId, to: PlayerId, treaty: Treaty)

enum Victory { case Lantern, Conquest, Score }
final case class Ending(winner: PlayerId, by: Victory)

final case class Options(seed: Long, width: Int = 44, height: Int = 26, rivals: Int = 3, turns: Int = 150,
    nation: Int = 0,
    /** What rivals make in their cities, of what they would. */
    rivalPercent: Int = 100)

/** All of a game at one moment. Nothing in it changes: what players do makes
  * another one, through [[Engine]]. So one can be kept, compared, tried things
  * on, or gone back to, and what is worked out from it is never out of date.
  */
final case class State private[game](
    rules: Rules, options: Options, land: Land, turn: Int, active: PlayerId, seed: Long, nextId: Int,
    players: Vector[Player], cities: SortedMap[CityId, City], troops: SortedMap[TroopId, Troop],
    improvements: SortedMap[Tile, String], relations: Map[(PlayerId, PlayerId), Relation], offers: Vector[Offer],
        ending: Option[Ending]
) {
  def grid: Grid = land.grid
  def isNight: Boolean = Clock.isNight(turn)
  def player(id: PlayerId): Player = players(id)
  def dark: Player = players.last
  def nations: Vector[Player] = players.init
  def living: Vector[Player] = nations.filter(_.alive)
  def nation(id: PlayerId): Option[Nation] = player(id).nation.map(rules.nations)
  def kind(t: Troop): TroopKind = rules.troop(t.kind)

  def terrain(t: Tile): Terrain = rules.terrains(land.terrain(t))
  def cover(t: Tile): Option[Cover] = land.cover(t).map(rules.covers)
  def resource(t: Tile): Option[Resource] = land.resource(t).map(rules.resources)
  def improvement(t: Tile): Option[Improvement] = improvements.get(t).map(rules.improvement)
  def isRough(t: Tile): Boolean = terrain(t).rough || cover(t).exists(_.rough)
  def isLand(t: Tile): Boolean = { val x = terrain(t); !x.water && !x.blocked }

  private lazy val cityByTile: Map[Tile, City] = cities.valuesIterator.map(c => c.tile -> c).toMap
  private lazy val troopsByTile: Map[Tile, Vector[Troop]] = troops.valuesIterator.toVector.groupBy(_.tile)
  def cityAt(t: Tile): Option[City] = cityByTile.get(t)
  def troopsAt(t: Tile): Vector[Troop] = troopsByTile.getOrElse(t, Vector.empty)
  def citiesOf(p: PlayerId): Vector[City] = cities.valuesIterator.filter(_.owner == p).toVector
  def troopsOf(p: PlayerId): Vector[Troop] = troops.valuesIterator.filter(_.owner == p).toVector

  def relation(a: PlayerId, b: PlayerId): Option[Relation] = relations.get(State.pair(a, b))
  def haveMet(a: PlayerId, b: PlayerId): Boolean = relations.contains(State.pair(a, b))
  /** The dark is at war with everyone. */
  def atWar(a: PlayerId, b: PlayerId): Boolean = a != b &&
      (player(a).isDark || player(b).isDark || relation(a, b).exists(_.war))

  def lampRadius(c: City): Int = 2 + (if(c.population >= 6) 1 else 0) +
      c.buildings.iterator.map(rules.building(_).light).sum

  /** Light comes of cities, lamp posts that stand on their land, and what is carried. */
  lazy val light: Light = {
    val fromCities = cities.valuesIterator.map { c =>
      val r = lampRadius(c)
      Lamp(c.tile, r, Math.max(1, r - 1), c.owner, Some(c.id))
    }.toVector
    val claimed = land.light(fromCities, false)
    val posts = improvements.iterator.flatMap { case (t, id) =>
      val r = rules.improvement(id).light
      // A lamp post extends the land of whoever's land it stands on, or touches.
      if(r == 0) None
      else (t +: grid.neighbors(t)).iterator.flatMap(n => claimed.cityAt(n)).nextOption().map(c => Lamp(t, r, r,
          cities(c).owner, Some(c)))
    }.toVector
    val carried = troops.valuesIterator.flatMap { t => val r = kind(t).light; if(r == 0) None else Some(Lamp(t.tile, r,
        r, t.owner, None)) }.toVector
    land.light(fromCities ++ posts ++ carried, isNight)
  }
  def ownerAt(t: Tile): Option[PlayerId] = light.ownerAt(t)

  // Worked out once for each, when asked for.
  private val seenBy = new mutable.HashMap[PlayerId, BitSet]
  /** What a player sees. In the dark of night one sees no further than the next tile. */
  def visible(p: PlayerId): BitSet = seenBy.getOrElseUpdate(p, {
    val b = BitSet.newBuilder
    def look(from: Tile, sight: Int): Unit =
      grid.within(from, sight).foreach(t => if(!isNight || light.isLit(t) || grid.distance(from, t) <= 1) b += t)
    troopsOf(p).foreach(t => look(t.tile, kind(t).sight))
    citiesOf(p).foreach(c => look(c.tile, 3))
    if(!player(p).isDark) grid.tiles.foreach(t => if(light.ownerAt(t).contains(p)) b += t)
    b.result()
  })

  private val accounts = new mutable.HashMap[CityId, CityAccount]
  def account(c: CityId): CityAccount = accounts.getOrElseUpdate(c, CityAccount.of(this, cities(c)))

  def score(p: PlayerId): Int =
    citiesOf(p).map(c => 4 + c.population * 2 + c.buildings.size).sum + player(p).techs.size * 3 +
        grid.tiles.count(t => light.ownerAt(t).contains(p)) / 4

  /** Tells states apart, the same on every platform. */
  def fingerprint: Long = {
    var h = 1469598103934665603L
    Codec.write(this).foreach(ch => h = (h ^ ch) * 1099511628211L)
    h
  }
}

object State {
  def pair(a: PlayerId, b: PlayerId): (PlayerId, PlayerId) = if((a: Int) < b) (a, b) else (b, a)
}
