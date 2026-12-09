package kindlemark.game

import scala.collection.immutable.{BitSet, SortedMap}

/** Makes new games. */
object MapMaker {
  /** Takes the first world, of those a seed leads to, that has room for everyone. */
  def game(rules: Rules, options: Options): State = {
    val dice = new Dice(options.seed)
    Iterator.continually(attempt(rules, options, dice)).take(50).flatten.nextOption()
      .getOrElse(throw new IllegalArgumentException(s"There is no room for ${options.rivals + 1} nations on ${options.width} by ${options.height}"))
  }

  private def attempt(rules: Rules, o: Options, dice: Dice): Option[State] = {
    val grid = new Grid(o.width, o.height)
    val land = shape(rules, grid, dice)
    starts(rules, land, o.rivals + 1, dice).map(start => populate(rules, o, land, start, dice))
  }

  /** Heights from 0 to 1000, smooth, and going around. */
  private def noise(grid: Grid, dice: Dice, cell: Int): Vector[Int] = {
    val columns = Math.max(2, grid.width / cell)
    val rows = grid.height / cell + 2
    val lattice = Vector.fill(rows, columns)(dice.below(1001))
    Vector.tabulate(grid.size) { i =>
      val x = grid.x(Tile(i)) * columns * 1000 / grid.width
      val y = grid.y(Tile(i)) * 1000 / cell
      val (cx, cy) = (x / 1000, y / 1000)
      val (fx, fy) = (x % 1000, y % 1000)
      def at(a: Int, b: Int): Int = lattice(b)(a % columns)
      val top = at(cx, cy) * (1000 - fx) + at(cx + 1, cy) * fx
      val bottom = at(cx, cy + 1) * (1000 - fx) + at(cx + 1, cy + 1) * fx
      ((top / 1000) * (1000 - fy) + (bottom / 1000) * fy) / 1000
    }
  }
  private def mixed(grid: Grid, dice: Dice): Vector[Int] = {
    val parts = Vector(noise(grid, dice, 9), noise(grid, dice, 5), noise(grid, dice, 2))
    Vector.tabulate(grid.size)(i => (parts(0)(i) * 5 + parts(1)(i) * 3 + parts(2)(i)) / 9)
  }

  private def shape(rules: Rules, grid: Grid, dice: Dice): Land = {
    val height = mixed(grid, dice)
    val wet = mixed(grid, dice)
    val odd = noise(grid, dice, 3)
    // The poles are sea, or cold.
    def pole(t: Tile): Int = { val d = Math.min(grid.y(t),
        grid.height - 1 - grid.y(t)); if(d < 3) (3 - d) * 110 else 0 }
    val level = Vector.tabulate(grid.size)(i => height(i) - pole(Tile(i)) / 2)
    val sea = level.sorted.apply(grid.size * 48 / 100)
    val peak = level.sorted.apply(grid.size * 965 / 1000)
    def terrain(t: Tile): String = {
      val h = level(t)
      if(h < sea) { if(grid.neighbors(t).exists(n => level(n) >= sea)) "shelf" else "deep" }
      else if(h >= peak) "torbase"
      else if(grid.y(t) < 3 || grid.y(t) >= grid.height - 3) "frost"
      else if(wet(t) > 590 && odd(t) > 560) "peat"
      else if(wet(t) < 400 && odd(t) > 480) "cinder"
      else if(wet(t) > 470) "moss"
      else "gravel"
    }
    val terrains = Vector.tabulate(grid.size)(i => terrain(Tile(i)))
    val covers = Vector.tabulate(grid.size) { i =>
      val fit = rules.covers.zipWithIndex.filter(_._1.on(terrains(i))).map { case (c, n) => c.id -> n }.toMap
      val roll = dice.below(100)
      val hilly = level(i) > sea + (peak - sea) * 62 / 100
      val pick =
        if(hilly && roll < 62) fit.get("ridge")
        else if(wet(i) > 520 && roll < 46) fit.get("oldwood").orElse(fit.get("reeds").filter(_ => roll < 30))
        else if(roll >= 97) fit.get("ruins")
        else if(roll >= 93) fit.get("glowcap")
        else if(roll < 8) fit.get("ridge")
        else None
      pick.getOrElse(-1).toByte
    }
    val resources = Vector.tabulate(grid.size) { i =>
      val fit = rules.resources.zipWithIndex.filter(_._1.on(terrains(i)))
      val some = dice.chance(if(terrains(i) == "shelf") 8 else 10)
      (if(some && fit.nonEmpty) dice.pick(fit)._2 else -1).toByte
    }
    new Land(grid, terrains.map(t => rules.terrainAt(t).toByte), covers, resources)
  }

  private def worth(rules: Rules, land: Land, t: Tile): Int = land.grid.within(t, 2).map { n =>
    val y = rules.terrains(land.terrain(n)).yields + land.cover(n).fold(Yields.none)(rules.covers(_).yields) +
        land.resource(n).fold(Yields.none)(rules.resources(_).yields)
    y.food * 3 + y.production * 3 + y.science + y.gold
  }.sum

  /** Good places, far from each other, that can be walked between or at least have land around. */
  private def starts(rules: Rules, land: Land, count: Int, dice: Dice): Option[Vector[Tile]] = {
    val grid = land.grid
    def dry(t: Tile): Boolean = { val x = rules.terrains(land.terrain(t)); !x.water && !x.blocked }
    val good = grid.tiles.filter { t =>
      dry(t) && rules.terrains(land.terrain(t)).yields.food > 0 && grid.y(t) >= 4 && grid.y(t) < grid.height - 4 &&
          grid.within(t, 3).count(dry) >= 22 && worth(rules, land, t) >= 70
    }.toVector
    val apart = Math.max(8, Math.min(grid.width, grid.height * 2) / (count + 1))
    @annotation.tailrec def go(chosen: Vector[Tile], left: Vector[Tile]): Vector[Tile] =
      if(chosen.size == count || left.isEmpty) chosen
      else {
        val t = left.head
        go(chosen :+ t, left.tail.filter(n => grid.distance(n, t) >= apart))
      }
    val chosen = go(Vector.empty, dice.shuffled(good))
    // Nobody begins with much better land than another.
    val worths = chosen.map(worth(rules, land, _))
    if(chosen.size < count || worths.max * 100 > worths.min * 135) None else Some(chosen)
  }

  private def populate(rules: Rules, o: Options, land: Land, starts: Vector[Tile], dice: Dice): State = {
    val others = dice.shuffled(rules.nations.indices.filterNot(_ == o.nation)).take(o.rivals)
    val nations = (o.nation +: others).zipWithIndex.map { case (n, i) => Player(PlayerId(i), Some(n), human = i == 0,
        gold = 20) }
    val dark = Player(PlayerId(nations.size), None, human = false)
    val empty = State(rules, o, land, 1, PlayerId(0), 0L, 1, nations :+ dark, SortedMap.empty, SortedMap.empty,
        SortedMap.empty, Map.empty, Vector.empty, None)
    val ch = new Change(empty)
    starts.zipWithIndex.foreach { case (t, i) =>
      val p = PlayerId(i)
      Vector(rules.troops.find(_.founds), rules.troops.find(k => k.isSoldier && !k.explores && !k.dark),
          rules.troops.find(_.builds)).flatten.foreach { k =>
        Movement.room(ch.state, p, k, t, near = true).foreach(at => ch.add(p, k, at))
      }
    }
    nations.foreach(p => ch.look(p.id))
    ch.outcome.state.copy(seed = dice.seed)
  }

  /** A game on land that is given, with nobody on it: for tests. */
  private[game] def on(rules: Rules, o: Options, land: Land): State = {
    val nations = Vector.tabulate(o.rivals +
        1)(i => Player(PlayerId(i), Some(i), human = i == 0, explored = BitSet.fromSpecific(0 until land.grid.size)))
    State(rules, o, land, 1, PlayerId(0), o.seed, 1, nations :+ Player(PlayerId(nations.size), None, human = false),
        SortedMap.empty, SortedMap.empty, SortedMap.empty, Map.empty, Vector.empty, None)
  }
}
