package kindlemark.game

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

import scala.collection.immutable.SortedMap

object Fixtures {
  lazy val rules: Rules = Rules.read(new String(Files.readAllBytes(Paths.get("assets/text/game.json")), StandardCharsets.UTF_8))

  def game(seed: Long = 1, rivals: Int = 3): State = MapMaker.game(rules, Options(seed, rivals = rivals))

  /** Flat grassland, or whatever else is said of some tiles, with nobody on it. Two nations, and the dark. */
  def flat(terrain: Map[Int, String] = Map.empty, cover: Map[Int, String] = Map.empty, width: Int = 24,
      height: Int = 14): State = {
    val g = new Grid(width, height)
    val land = new Land(
      g,
      Vector.tabulate(g.size)(i => rules.terrainAt(terrain.getOrElse(i, "moss")).toByte),
      Vector.tabulate(g.size)(i => cover.get(i).fold(-1)(rules.coverAt).toByte),
      Vector.fill(g.size)(-1.toByte)
    )
    MapMaker.on(rules, Options(7L, width, height, rivals = 1), land)
  }
  /** The same, with settlers of both in corners, so that neither is out of the game. */
  def peopled(terrain: Map[Int, String] = Map.empty): State = {
    val s = flat(terrain)
    s.put(A, "settler", s.at(0, 13))._1.put(B, "settler", s.at(12, 13))._1
  }
  val A: PlayerId = PlayerId(0)
  val B: PlayerId = PlayerId(1)
  val Dark: PlayerId = PlayerId(2)

  extension(s: State) {
    def put(owner: PlayerId, kind: String, tile: Tile, change: Troop => Troop = identity): (State, TroopId) = {
      val id = TroopId(s.nextId)
      val t = change(Troop(id, owner, kind, tile, rules.troop(kind).moves))
      (s.copy(nextId = s.nextId + 1, troops = s.troops.updated(id, t)), id)
    }
    def found(owner: PlayerId, tile: Tile, change: City => City = identity): (State, CityId) = {
      val id = CityId(s.nextId)
      val capital = if(s.citiesOf(owner).isEmpty) Some(owner) else None
      (s.copy(nextId = s.nextId + 1, cities = s.cities.updated(id,
          change(City(id, owner, capital, s"City $id", tile)))), id)
    }
    def wars(a: PlayerId, b: PlayerId): State = s.copy(relations = s.relations.updated(State.pair(a, b),
        Relation(war = true)))
    def meets(a: PlayerId, b: PlayerId): State = s.copy(relations = s.relations.updated(State.pair(a, b), Relation()))
    def knowing(p: PlayerId, techs: String*): State = s.copy(players = s.players.updated(p,
        { val x = s.player(p); x.copy(techs = x.techs ++ techs) }))
    def at(x: Int, y: Int): Tile = s.grid.at(x, y).get
    def run(p: PlayerId, c: Command): Outcome = Engine.run(s, p,
        c).fold(r => throw new AssertionError(s"$c: ${r.reason}"), identity)
    def refusal(p: PlayerId, c: Command): String = Engine.refusal(s, p, c).fold("")(_.reason)
    /** Until it is that player's turn again. */
    def round(p: PlayerId): State = {
      var now = s.run(p, Command.EndTurn).state
      while(now.active != p && now.ending.isEmpty) now = now.run(now.active, Command.EndTurn).state
      now
    }
  }

  /** What must hold of every state, whatever was done. */
  def faults(s: State): Vector[String] = {
    val out = Vector.newBuilder[String]
    def check(holds: Boolean, what: => String): Unit = if(!holds) out += what
    val range = 0 until s.grid.size
    s.troops.foreach { case (id, t) =>
      check(t.id == id, s"troop $id is filed wrongly")
      check(range.contains(t.tile: Int), s"troop $id is nowhere")
      check(t.health >= 1 && t.health <= 100, s"troop $id has ${t.health} health")
      check(t.moves >= 0 && t.moves <= s.kind(t).moves, s"troop $id has ${t.moves} moves")
      check(t.dug >= 0 && t.dug <= 3, s"troop $id is dug in ${t.dug}")
      check(s.player(t.owner).alive, s"troop $id is of the dead")
      check(Movement.canStand(s, t.owner, s.kind(t), t.tile),
          s"troop $id, ${t.kind}, stands on ${s.terrain(t.tile).id}")
      check(s.kind(t).dark == s.player(t.owner).isDark, s"troop $id, ${t.kind}, is not for player ${t.owner}")
    }
    s.troops.values.groupBy(_.tile).foreach { case (tile, all) =>
      check(all.map(_.owner).toSet.size == 1, s"two owners on tile $tile")
      all.groupBy(s.kind(_).role).foreach { case (role, same) => check(same.size == 1,
          s"${same.size} of $role on tile $tile") }
      s.cityAt(tile).foreach(c => check(all.forall(_.owner == c.owner), s"strangers in ${c.name}"))
    }
    s.cities.foreach { case (id, c) =>
      check(c.id == id, s"city $id is filed wrongly")
      check(s.isLand(c.tile), s"${c.name} is not on land")
      check(c.population >= 1 && c.food >= 0 && c.production >= 0,
          s"${c.name} has ${c.population} people, ${c.food} food, ${c.production} production")
      check(c.health >= 0 && c.health <= 100, s"${c.name} has ${c.health} health")
      check(c.buildings.forall(b => s.rules.buildings.exists(_.id == b)), s"${c.name} has an unknown building")
      check(c.queue.forall(q => s.rules.product(q).nonEmpty), s"${c.name} makes something unknown")
      check(!s.player(c.owner).isDark && s.player(c.owner).alive, s"${c.name} is of nobody")
      check(s.light.isLit(c.tile) && s.light.cityAt(c.tile).contains(c.id), s"${c.name} is in the dark, or not its own")
      val a = s.account(c.id)
      check(a.worked.size <= c.population && a.worked.distinct.size == a.worked.size,
          s"${c.name} works ${a.worked.size} tiles with ${c.population} people")
      check(a.worked.forall(t => s.light.isLit(t) && s.light.cityAt(t).contains(c.id)),
          s"${c.name} works what it cannot")
      check(a.total.food >= 0 && a.total.production >= 0 && a.total.science >= 0 && a.total.gold >= 0,
          s"${c.name} makes less than nothing")
    }
    val tiles = s.cities.values.toVector
    for(a <- tiles; b <- tiles if (a.id: Int) < b.id) check(s.grid.distance(a.tile, b.tile) >= Engine.Apart,
        s"${a.name} and ${b.name} are too close")
    s.improvements.foreach { case (t, i) => check(s.isLand(t) && s.cityAt(t).isEmpty &&
        s.rules.improvements.exists(_.id == i), s"improvement $i on tile $t") }
    s.players.foreach { p =>
      check(p.gold >= 0 && p.science >= 0, s"player ${p.id} has ${p.gold} gold, ${p.science} science")
      check(p.techs.forall(t => s.rules.tech(t).after.forall(p.techs)), s"player ${p.id} knows what it cannot")
      check(p.researching.forall(t => !p.techs(t)), s"player ${p.id} studies what it knows")
      if(p.alive && !p.isDark) check(s.visible(p.id).subsetOf(p.explored), s"player ${p.id} sees what it does not know")
    }
    s.relations.foreach { case ((a, b), r) =>
      check((a: Int) < b && !s.player(b).isDark, s"a relation of $a and $b")
      check(!(r.war && r.trade), s"$a and $b trade at war")
    }
    s.offers.foreach(o => check(s.player(o.from).alive && s.player(o.to).alive && s.haveMet(o.from, o.to), s"offer $o"))
    check(s.offers.distinct.size == s.offers.size, "an offer is there twice")
    check((s.troops.keys.map(t => t: Int) ++ s.cities.keys.map(c => c: Int)).forall(_ < s.nextId),
        "an id is to come again")
    check(s.ending.nonEmpty || s.player(s.active).alive, "the dead are to move")
    out.result()
  }
}
