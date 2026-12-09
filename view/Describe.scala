package kindlemark
package core

import kindlemark.game._

/** Words for rules and numbers, with the markup of the interface. */
object Describe {
  /** The pictures of what land gives, and how much of it. */
  def parts(y: Yields): Vector[(String, Int)] =
    Vector("bread" -> y.food, "craft" -> y.production, "lore" -> y.science, "trade" -> y.gold)
  private val words = Map("bread" -> "food", "craft" -> "production", "lore" -> "science", "trade" -> "gold")
  def yields(y: Yields): String =
    parts(y).collect { case (icon, n) if n != 0 => s"$n [$icon]" }.mkString("   ")
  private def gains(y: Yields, percent: Boolean): Vector[String] = parts(y).collect {
    case (icon, n) if n != 0 => s"${signed(n)}${if(percent) "%" else ""} [$icon] ${words(icon)}"
  }
  def signed(n: Int): String = if(n >= 0) s"+$n" else n.toString
  def toned(n: Int): String = if(n > 0) s"{++$n}" else if(n < 0) s"{-$n}" else "0"
  def plural(n: Int, one: String): String = if(n == 1) s"1 $one" else s"$n ${one}s"
  def turns(n: Int): String = plural(n, "turn")

  /** How many turns something takes, if it ever comes about. */
  def turnsFor(missing: Int, perTurn: Int): Option[Int] =
    if(missing <= 0) Some(1) else if(perTurn <= 0) None else Some((missing + perTurn - 1) / perTurn)

  def icon(p: Product): String = p match {
    case b: Building if b.wins || b.unique => "marvel"
    case b: Building if b.light > 0 => "light"
    case b: Building if b.defense > 0 => "wall"
    case b: Building =>
      val y = b.yields + b.percent
      parts(y).maxBy(_._2)._1
    case k: TroopKind if k.founds => "foundicon"
    case k: TroopKind if k.builds => "raiseicon"
    case k: TroopKind if k.explores => "roam"
    case k: TroopKind if k.isRanged => "target"
    case k: TroopKind if k.against.nonEmpty => "holdicon"
    case k: TroopKind if k.moves > 2 => "f_riding"
    case _: TroopKind => "might"
  }

  /** What something is good for, in a line or a few. */
  def product(r: Rules, p: Product): String = p match {
    case b: Building =>
      val light = if(b.light > 0) Vector(s"Light reaches ${Describe.plural(b.light, "tile")} further: more land") else Vector.empty
      val defense = if(b.defense > 0) Vector(s"The city is ${b.defense}% harder to take") else Vector.empty
      val wins = if(b.wins) Vector("{*Wins the game}") else if(b.unique) Vector("A part of the Great Lantern") else Vector.empty
      val after = b.after.map(a => s"{~After ${r.building(a).name}}").toVector
      (wins ++ gains(b.yields, percent = false) ++ gains(b.percent, percent = true) ++ light ++ defense ++
          after).mkString("\n")
    case k: TroopKind => troop(r, k)
  }
  def troop(r: Rules, k: TroopKind): String = {
    val job =
      if(k.founds) Vector("Found a new city, and are gone")
      else if(k.builds) Vector("Make farms, mines and lamp posts")
      else if(k.explores) Vector("Carry a light, and can explore by themselves")
      else if(k.water) Vector("Go on water")
      else Vector.empty
    val fight = if(k.isSoldier) Vector(s"[might] ${k.strength} strength") else Vector.empty
    val range = if(k.isRanged) Vector(s"[target] Strike from ${k.range} tiles away, unharmed") else Vector.empty
    val against = k.against.toVector.sortBy(_._1).map { case (id, n) => s"+$n% against ${r.troop(id).name}" }
    (job ++ fight ++ Vector(s"[steps] ${plural(k.moves, "move")}") ++ range ++ against).mkString("\n")
  }
  def improvement(i: Improvement): String = {
    val light = if(i.light > 0) Vector("Lights the land around it, which becomes ours") else Vector.empty
    (Vector(yields(i.yields)).filter(_.nonEmpty) ++ light :+ s"Takes ${turns(i.turns)}").mkString("\n")
  }

  /** What knowing a tech allows. */
  def unlocks(r: Rules, tech: String): Vector[(String, String, String)] =
    r.buildings.filter(_.tech.contains(tech)).map(b => (icon(b), b.name, product(r, b))) ++
      r.troops.filter(_.tech.contains(tech)).map(k => (icon(k), k.name, product(r, k))) ++
      r.improvements.filter(_.tech.contains(tech)).map(i => ("raiseicon", i.name, improvement(i))) ++
      r.improvements.flatMap(i => i.better.collect { case (`tech`, y) =>
        ("raiseicon", s"Better ${i.name.toLowerCase}s", s"${yields(y)} more from each ${i.name.toLowerCase}")
      })

  def order(v: PlayerView, t: Troop): String = t.order match {
    case Some(Order.Goto(to)) =>
      v.path(t, to) match {
        case Some(_) => "On the way"
        case None => "The way is blocked"
      }
    case Some(Order.Fortified) => if(t.dug > 0) s"On guard, {+${t.dug * 10}% harder to beat}" else "On guard"
    case Some(Order.Asleep) => "Asleep, until a foe comes near"
    case Some(Order.Improving(i, left)) => s"Making a ${v.rules.improvement(i).name.toLowerCase}: ${turns(left)}"
    case None if t.auto => if(v.kind(t).builds) "Working by themselves" else "Exploring by themselves"
    case None => if(t.moves > 0) "{*Waiting for orders}" else "Done for this turn"
  }

  /** The time of day, and how long it lasts. */
  def clock(v: PlayerView): String =
    if(v.isNight) s"Night. Day in ${turns(Clock.left(v.turn))}" else s"Day. Night in ${turns(Clock.left(v.turn))}"

  def victory(by: Victory): String = by match {
    case Victory.Lantern => "by lighting the Great Lantern"
    case Victory.Conquest => "as the last nation there is"
    case Victory.Score => "with the highest score when time ran out"
  }
}

/** What a troop can be told to do, for buttons and keys alike. */
final case class Action(
    id: String, label: String, icon: String, key: String, command: Command, refusal: Option[Refusal], tip: String
)
object Actions {
  def of(v: PlayerView, t: Troop): Vector[Action] = {
    val k = v.kind(t)
    def act(id: String, label: String, icon: String, key: String, c: Command, tip: String): Action =
      Action(id, label, icon, key, c, v.refusal(c), tip)
    val idle = t.order.isEmpty && !t.auto
    val found =
      if(k.founds) Vector(act("found", "Found a city", "foundicon", "B", Command.Found(t.id),
        "Settles here for good. A city lights the land around it, which becomes ours."))
      else Vector.empty
    val land = if(!k.builds) Vector.empty else {
      val here = v.improvementsAt(t.tile)
      // What could be done here, then what has to wait for a tech or another place.
      here.zipWithIndex.map { case (i, n) =>
        act(s"improve:${i.id}", i.name, s"r_${i.id}", (n + 1).toString, Command.Improve(t.id, i.id),
          Describe.improvement(i))
      }
    }
    val auto =
      if(t.auto) Vector.empty
      else if(k.builds) Vector(act("auto", "Work alone", "gear", "A", Command.Automate(t.id),
        "They choose what to make and where, until told otherwise."))
      else if(k.explores) Vector(act("auto", "Explore alone", "roam", "A", Command.Automate(t.id),
        "They look for land that nobody has seen, until told otherwise."))
      else Vector.empty
    val rest =
      if(!idle) Vector(act("wake", "Wake up", "sun", "X", Command.Wake(t.id), "Forgets what they were told to do."))
      else if(k.isSoldier) Vector(act("guard", "Guard", "holdicon", "F", Command.Fortify(t.id),
        "Stays here. Each turn makes them 10% harder to beat, up to 30%, and they heal in the light."))
      else Vector(act("sleep", "Sleep", "sleep", "F", Command.Sleep(t.id), "Stays here until a foe comes near."))
    val skip =
      if(idle && t.moves > 0) Vector(act("skip", "Skip turn", "skip", "Space", Command.Skip(t.id),
        "Does nothing more this turn."))
      else Vector.empty
    found ++ land ++ auto ++ rest ++ skip
  }
}
