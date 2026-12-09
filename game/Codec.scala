package kindlemark.game

import scala.collection.immutable.{BitSet, SortedMap, SortedSet}

import JsonValue.{Bool, Null, Num, Str, arr, ints, obj, strings}

/** Games as text. Everything of a state is written, in an order that is always
  * the same, so two states are alike when their texts are.
  */
object Codec {
  val Version = 1
  final class Unreadable(why: String) extends RuntimeException(why)

  private def num(n: Int): JsonValue = Num(n.toDouble)
  private def opt[A](o: Option[A])(f: A => JsonValue): JsonValue = o.fold[JsonValue](Null)(f)
  // A digit for each tile, 0 being nothing.
  private def digits(all: Vector[Byte]): JsonValue = Str(all.map(b => ('0' + b + 1).toChar).mkString)
  private def bytes(v: JsonValue): Vector[Byte] = v.string.map(c => (c - '0' - 1).toByte).toVector
  /** Runs of numbers that follow each other, as pairs. */
  private def runs(all: BitSet): JsonValue = {
    val out = Vector.newBuilder[Int]
    var from = -1
    var last = -2
    all.foreach { n =>
      if(n != last + 1) {
        if(from >= 0) { out += from; out += last }
        from = n
      }
      last = n
    }
    if(from >= 0) { out += from; out += last }
    ints(out.result())
  }
  private def bits(v: JsonValue): BitSet = BitSet.fromSpecific(v.ints.grouped(2).flatMap(r => r(0) to r(1)))

  def write(s: State): String = {
    val (terrains, covers, resources) = s.land.raw
    obj(
      "version" -> num(Version),
      "options" -> obj("seed" -> Str(s.options.seed.toString), "width" -> num(s.options.width),
          "height" -> num(s.options.height), "rivals" -> num(s.options.rivals),
        "turns" -> num(s.options.turns), "nation" -> num(s.options.nation), "rivalPercent" -> num(s.options.rivalPercent)),
      "terrains" -> digits(terrains), "covers" -> digits(covers), "resources" -> digits(resources),
      "turn" -> num(s.turn), "active" -> num(s.active), "seed" -> Str(s.seed.toString), "nextId" -> num(s.nextId),
      "players" -> arr(s.players.map(player)), "cities" -> arr(s.cities.values.map(city)),
          "troops" -> arr(s.troops.values.map(troop)),
      "improvements" -> arr(s.improvements.map { case (t, i) => arr(Vector(num(t), Str(i))) }),
      "relations" -> arr(s.relations.toVector.sortBy { case ((a, b), _) => (a: Int, b: Int) }.map { case ((a, b), r) =>
        obj("a" -> num(a), "b" -> num(b), "war" -> Bool(r.war), "trade" -> Bool(r.trade), "truce" -> num(r.truceUntil))
      }),
      "offers" -> arr(s.offers.map(o => obj("from" -> num(o.from), "to" -> num(o.to),
          "treaty" -> Str(o.treaty.toString)))),
      "ending" -> opt(s.ending)(e => obj("winner" -> num(e.winner), "by" -> Str(e.by.toString)))
    ).write
  }
  private def player(p: Player): JsonValue = obj("nation" -> opt(p.nation)(num), "human" -> Bool(p.human),
      "gold" -> num(p.gold), "science" -> num(p.science), "techs" -> strings(p.techs),
    "researching" -> opt(p.researching)(Str(_)), "explored" -> runs(p.explored), "founded" -> num(p.founded),
        "alive" -> Bool(p.alive))
  private def city(c: City): JsonValue = obj("id" -> num(c.id), "owner" -> num(c.owner),
      "capitalOf" -> opt(c.capitalOf)(num), "name" -> Str(c.name), "tile" -> num(c.tile),
      "population" -> num(c.population),
    "food" -> num(c.food), "production" -> num(c.production), "queue" -> strings(c.queue),
        "buildings" -> strings(c.buildings), "focus" -> Str(c.focus.toString), "health" -> num(c.health))
  private def troop(t: Troop): JsonValue = obj("id" -> num(t.id), "owner" -> num(t.owner), "kind" -> Str(t.kind),
      "tile" -> num(t.tile), "moves" -> num(t.moves), "health" -> num(t.health),
    "acted" -> Bool(t.acted), "order" -> opt(t.order)(order), "dug" -> num(t.dug), "auto" -> Bool(t.auto))
  private def order(o: Order): JsonValue = o match {
    case Order.Goto(to) => obj("do" -> Str("goto"), "to" -> num(to))
    case Order.Fortified => obj("do" -> Str("fortified"))
    case Order.Asleep => obj("do" -> Str("asleep"))
    case Order.Improving(i, left) => obj("do" -> Str("improving"), "what" -> Str(i), "left" -> num(left))
  }

  /** Reads a game, or says why it cannot. */
  def read(rules: Rules, text: String): State = try {
    val v = JsonValue.parse(text)
    if(v("version").intOr(0) != Version) throw new Unreadable(s"This game is of version ${v("version").intOr(0)}, and only $Version can be read.")
    val o = v("options")
    val options = Options(o("seed").string.toLong, o("width").int, o("height").int, o("rivals").int, o("turns").int,
      o("nation").int, o("rivalPercent").intOr(100))
    def some[A](x: JsonValue)(f: JsonValue => A): Option[A] = if(x.isNull) None else Some(f(x))
    State(
      rules, options, new Land(new Grid(options.width, options.height), bytes(v("terrains")), bytes(v("covers")),
          bytes(v("resources"))),
      v("turn").int, PlayerId(v("active").int), v("seed").string.toLong, v("nextId").int,
      v("players").items.zipWithIndex.map { case (p, i) =>
        Player(PlayerId(i), some(p("nation"))(_.int), p("human").boolean, p("gold").int, p("science").int,
            SortedSet.from(p("techs").strings), some(p("researching"))(_.string), bits(p("explored")), p("founded").int,
            p("alive").boolean)
      },
      SortedMap.from(v("cities").items.map { c =>
        CityId(c("id").int) -> City(CityId(c("id").int), PlayerId(c("owner").int),
            some(c("capitalOf"))(x => PlayerId(x.int)), c("name").string, Tile(c("tile").int), c("population").int,
            c("food").int,
          c("production").int, c("queue").strings, SortedSet.from(c("buildings").strings),
              Focus.valueOf(c("focus").string), c("health").int)
      }),
      SortedMap.from(v("troops").items.map { t =>
        TroopId(t("id").int) -> Troop(TroopId(t("id").int), PlayerId(t("owner").int), t("kind").string,
            Tile(t("tile").int), t("moves").int, t("health").int, t("acted").boolean,
          some(t("order"))(readOrder), t("dug").int,
          t("auto").booleanOr(false))
      }),
      SortedMap.from(v("improvements").items.map(x => Tile(x.items(0).int) -> x.items(1).string)),
      v("relations").items.map(r => (PlayerId(r("a").int), PlayerId(r("b").int)) -> Relation(r("war").boolean,
          r("trade").boolean, r("truce").int)).toMap,
      v("offers").items.map(x => Offer(PlayerId(x("from").int), PlayerId(x("to").int),
          Treaty.valueOf(x("treaty").string))),
      some(v("ending"))(e => Ending(PlayerId(e("winner").int), Victory.valueOf(e("by").string)))
    )
  } catch {
    case e: Unreadable => throw e
    case e: RuntimeException => throw new Unreadable(s"This is not a game that can be read: ${e.getMessage}")
  }
  private def readOrder(v: JsonValue): Order = v("do").string match {
    case "goto" => Order.Goto(Tile(v("to").int))
    case "fortified" => Order.Fortified
    case "asleep" => Order.Asleep
    case "improving" => Order.Improving(v("what").string, v("left").int)
    case other => throw new Unreadable(s"There is no order $other.")
  }
}
