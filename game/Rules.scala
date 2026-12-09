package kindlemark.game

/** What land, people and buildings give. All of the game is in whole numbers,
  * so that it goes the same way on every platform.
  */
final case class Yields(food: Int = 0, production: Int = 0, science: Int = 0, gold: Int = 0) {
  def +(o: Yields): Yields = Yields(food + o.food, production + o.production, science + o.science, gold + o.gold)
  def percent(p: Yields): Yields =
    Yields(food + food * p.food / 100, production + production * p.production / 100, science +
        science * p.science / 100, gold + gold * p.gold / 100)
  /** Some percent of all but food, which people need. */
  def part(p: Int): Yields = Yields(food, production * p / 100, science * p / 100, gold * p / 100)
  /** Nothing gives less than nothing. */
  def floor: Yields = Yields(Math.max(0, food), Math.max(0, production), Math.max(0, science), Math.max(0, gold))
}
object Yields { val none: Yields = Yields() }

final case class Terrain(id: String, name: String, yields: Yields, water: Boolean, deep: Boolean, blocked: Boolean,
    rough: Boolean)
final case class Cover(id: String, name: String, yields: Yields, rough: Boolean, shelter: Int, on: Set[String])
final case class Resource(id: String, name: String, yields: Yields, on: Set[String])

/** What workers make of land. */
final case class Improvement(
    id: String, name: String, yields: Yields, turns: Int, light: Int, tech: Option[String],
    terrains: Set[String], covers: Set[String], bare: Boolean,
    /** What it gives besides, to those who know a tech. */
    better: Option[(String, Yields)]
)

/** What a city can make. */
sealed trait Product {
  def id: String
  def name: String
  def cost: Int
  def tech: Option[String]
}

final case class Building(
    id: String, name: String, cost: Int, tech: Option[String], yields: Yields, percent: Yields,
    light: Int, defense: Int, after: Option[String], unique: Boolean, wins: Boolean
) extends Product

enum Role { case Civilian, Soldier }

final case class TroopKind(
    id: String, name: String, cost: Int, tech: Option[String], role: Role, moves: Int, sight: Int,
    strength: Int, range: Int, light: Int, water: Boolean, founds: Boolean, builds: Boolean, explores: Boolean,
    dark: Boolean,
        against: Map[String, Int],
    body: String, arm: String, gear: String
) extends Product {
  def isSoldier: Boolean = role == Role.Soldier
  def isRanged: Boolean = range > 1
}

/** @param row where it is shown among those that need as many others, in halves from the top */
final case class Tech(id: String, name: String, cost: Int, after: Vector[String], row: Int)
final case class Nation(id: String, name: String, leader: String, color: Int, cities: Vector[String])

/** Everything that can be looked up. What refers to something that is not there
  * is found when rules are read, rather than in the middle of a game.
  */
final class Rules(
    val terrains: Vector[Terrain], val covers: Vector[Cover], val resources: Vector[Resource],
        val improvements: Vector[Improvement],
    val buildings: Vector[Building], val troops: Vector[TroopKind], val techs: Vector[Tech], val nations: Vector[Nation]
) {
  private def byId[A](all: Vector[A])(id: A => String): Map[String, A] = all.map(a => id(a) -> a).toMap
  private val improvementById = byId(improvements)(_.id)
  private val buildingById = byId(buildings)(_.id)
  private val troopById = byId(troops)(_.id)
  private val techById = byId(techs)(_.id)
  private val terrainIndex = terrains.zipWithIndex.map { case (t, i) => t.id -> i }.toMap
  private val coverIndex = covers.zipWithIndex.map { case (c, i) => c.id -> i }.toMap
  private val resourceIndex = resources.zipWithIndex.map { case (r, i) => r.id -> i }.toMap

  def improvement(id: String): Improvement = improvementById(id)
  def building(id: String): Building = buildingById(id)
  def troop(id: String): TroopKind = troopById(id)
  def tech(id: String): Tech = techById(id)
  def product(id: String): Option[Product] = buildingById.get(id).orElse(troopById.get(id))
  def terrainAt(id: String): Int = terrainIndex(id)
  def coverAt(id: String): Int = coverIndex(id)
  def resourceAt(id: String): Int = resourceIndex(id)

  /** What is wrong with these rules, if anything. */
  def problems: Vector[String] = {
    val names = Vector(terrains.map(_.id), covers.map(_.id), resources.map(_.id), improvements.map(_.id),
        techs.map(_.id), nations.map(_.id), buildings.map(_.id) ++ troops.map(_.id))
    val twice = names.flatMap(ids => ids.diff(ids.distinct)).map(id => s"There are two of $id")
    def missing(what: String, ids: Iterable[String], known: Set[String]): Vector[String] =
      ids.iterator.filterNot(known).map(id => s"$what: there is no $id").toVector
    val t = terrains.map(_.id).toSet
    val c = covers.map(_.id).toSet
    val k = techs.map(_.id).toSet
    val links =
      covers.flatMap(x => missing(x.id, x.on, t)) ++ resources.flatMap(x => missing(x.id, x.on, t)) ++
        improvements.flatMap(x => missing(x.id, x.terrains, t) ++ missing(x.id, x.covers, c) ++
            missing(x.id, x.tech, k) ++
          missing(x.id, x.better.map(_._1), k)) ++
        buildings.flatMap(x => missing(x.id, x.tech, k) ++ missing(x.id, x.after, buildings.map(_.id).toSet)) ++
        troops.flatMap(x => missing(x.id, x.tech, k) ++ missing(x.id, x.against.keys, troops.map(_.id).toSet)) ++
        techs.flatMap(x => missing(x.id, x.after, k))
    // Each tech comes after what it needs, so there is no way around in a circle.
    val order = techs.map(_.id)
    val early = techs.flatMap(x => x.after.filter(a => order.indexOf(a) >= order.indexOf(x.id)).map(a => s"${x.id} comes before $a, which it needs"))
    val needed =
      (if(troops.exists(_.founds)) Vector.empty else Vector("Nothing founds cities")) ++
        (if(troops.exists(_.builds)) Vector.empty else Vector("Nothing improves land")) ++
        (if(troops.exists(_.dark)) Vector.empty else Vector("There is nothing in the dark")) ++
        (if(buildings.exists(_.wins)) Vector.empty else Vector("Nothing that is built wins"))
    twice ++ links ++ early ++ needed
  }
}

object Rules {
  final class Broken(problems: Vector[String]) extends RuntimeException(problems.mkString("\n"))

  /** Reads rules, and refuses any that do not hang together. */
  def read(text: String): Rules = {
    val json = JsonValue.parse(text)
    def all[A](name: String)(f: JsonValue => A): Vector[A] = json(name).items.map(f)
    def text0(v: JsonValue): Option[String] = if(v.isNull) None else Some(v.string)
    def strings(v: JsonValue): Vector[String] = if(v.isNull) Vector.empty else v.strings
    def yields(v: JsonValue): Yields =
      if(v.isNull) Yields.none else Yields(v("food").intOr(0), v("production").intOr(0), v("science").intOr(0),
          v("gold").intOr(0))
    val rules = new Rules(
      all("terrains")(v => Terrain(v("id").string, v("name").string, yields(v("yields")), v("water").booleanOr(false),
          v("deep").booleanOr(false), v("blocked").booleanOr(false), v("rough").booleanOr(false))),
      all("covers")(v => Cover(v("id").string, v("name").string, yields(v("yields")), v("rough").booleanOr(false),
          v("shelter").intOr(0), strings(v("on")).toSet)),
      all("resources")(v => Resource(v("id").string, v("name").string, yields(v("yields")), strings(v("on")).toSet)),
      all("improvements")(v => Improvement(v("id").string, v("name").string, yields(v("yields")), v("turns").int,
          v("light").intOr(0), text0(v("tech")),
        strings(v("terrains")).toSet, strings(v("covers")).toSet, v("bare").booleanOr(false),
          if(v("better").isNull) None else Some((v("better")("tech").string, yields(v("better")("yields")))))),
      all("buildings")(v => Building(v("id").string, v("name").string, v("cost").int, text0(v("tech")),
          yields(v("yields")), yields(v("percent")),
        v("light").intOr(0), v("defense").intOr(0), text0(v("after")), v("unique").booleanOr(false),
            v("wins").booleanOr(false))),
      all("troops")(v => TroopKind(v("id").string, v("name").string, v("cost").int, text0(v("tech")),
        if(v("strength").intOr(0) > 0) Role.Soldier else Role.Civilian, v("moves").int, v("sight").intOr(2),
            v("strength").intOr(0), v("range").intOr(1), v("light").intOr(0),
        v("water").booleanOr(false), v("founds").booleanOr(false), v("builds").booleanOr(false),
            v("explores").booleanOr(false), v("dark").booleanOr(false),
        if(v("against").isNull) Map.empty else v("against").entries.map { case (id, n) => id -> n.int }.toMap,
        v("body").stringOr(""), v("arm").stringOr(""), v("gear").stringOr(""))),
      all("techs")(v => Tech(v("id").string, v("name").string, v("cost").int, strings(v("after")), v("row").intOr(0))),
      all("nations")(v => Nation(v("id").string, v("name").string, v("leader").string,
          Integer.parseInt(v("color").string, 16), v("cities").strings))
    )
    val problems = rules.problems
    if(problems.nonEmpty) throw new Broken(problems)
    rules
  }
}
