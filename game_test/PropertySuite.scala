package kindlemark.game

import org.scalatest.funsuite.AnyFunSuite

/** What must hold in any game, tried on many. */
class PropertySuite extends AnyFunSuite {
  import Fixtures._

  /** Plays everyone, and looks at each state on the way. */
  private def play(seed: Long, turns: Int)(look: (Session, State) => Unit): Session = {
    val s = Session(game(seed))
    var guard = 0
    while(s.state.ending.isEmpty && s.state.turn <= turns) {
      if(s.isBusy) s.step() else s.stepForMe()
      look(s, s.state)
      guard += 1
      assert(guard < turns * 4000, s"turn ${s.state.turn} does not end")
    }
    s
  }

  test("every state of many games is sound, and nobody asks for what cannot be done") {
    for(seed <- 1L to 6L) {
      val s = play(seed, 90) { (session, state) =>
        val f = faults(state)
        assert(f.isEmpty, s"seed $seed turn ${state.turn} after ${session.journal.last}: ${f.mkString("; ")}")
      }
      assert(s.refusals == 0, s"seed $seed")
    }
  }
  test("the same seed and commands lead to the same game") {
    val one = play(3, 60)((_, _) => ())
    val two = play(3, 60)((_, _) => ())
    assert(one.state.fingerprint == two.state.fingerprint && one.journal == two.journal)
    assert(Session.replay(game(3), one.journal).map(_.fingerprint) == Right(one.state.fingerprint))
  }
  test("a game that is saved and read goes on as if it had not been") {
    val s = play(4, 40)((_, _) => ())
    val text = Codec.write(s.state)
    val read = Codec.read(rules, text)
    assert(Codec.write(read) == text)
    // All of it, not only what is written.
    assert(read.copy(land = s.state.land) == s.state && read.land.raw == s.state.land.raw)
    val dug = s.state.copy(troops = s.state.troops.map { case (id, t) => id -> t.copy(dug = 2,
        order = Some(Order.Improving("terrace", 2)), acted = true) })
    assert(Codec.read(rules, Codec.write(dug)).troops == dug.troops)
    val a = Session(s.state)
    val b = Session(read)
    for(_ <- 1 to 1500) { Vector(a, b).foreach(x => if(x.isBusy) x.step() else x.stepForMe()) }
    assert(a.state.turn > 41 && a.state.fingerprint == b.state.fingerprint)
  }
  test("whatever is asked for, a state stays sound, and a refusal changes nothing") {
    for(seed <- 11L to 14L) {
      val dice = new Dice(seed)
      var s = game(seed)
      var (done, refused) = (0, 0)
      for(_ <- 1 to 6000 if s.ending.isEmpty) {
        val c = anything(s, dice)
        // Now and then someone asks who is not to move.
        val by = if(dice.chance(95)) s.active else PlayerId(dice.below(s.players.size))
        val before = s.fingerprint
        Engine.run(s, by, c) match {
          case Left(r) =>
            refused += 1
            assert(r.reason.nonEmpty && Engine.refusal(s, by, c).contains(r) && s.fingerprint == before)
          case Right(o) =>
            done += 1
            assert(Engine.refusal(s, by, c).isEmpty && s.fingerprint == before, c)
            s = o.state
            val f = faults(s)
            assert(f.isEmpty, s"seed $seed after $c: ${f.mkString("; ")}")
        }
      }
      assert(done > 300 && refused > 300, s"$done $refused")
    }
  }
  private def anything(s: State, dice: Dice): Command = {
    val troop = TroopId(if(s.troops.isEmpty || dice.chance(5)) dice.below(s.nextId +
        2) else dice.pick(s.troops.keys.toVector))
    val city = CityId(if(s.cities.isEmpty || dice.chance(5)) dice.below(s.nextId +
        2) else dice.pick(s.cities.keys.toVector))
    val from = s.troops.get(troop).map(_.tile)
    val tile = from.filter(_ => dice.chance(90)).map(t => dice.pick(s.grid.within(t,
        3))).getOrElse(Tile(dice.below(s.grid.size + 4) - 2))
    val player = PlayerId(dice.below(s.players.size + 1))
    dice.below(20) match {
      case 0 | 1 | 2 | 3 => Command.Move(troop, tile)
      case 4 | 5 => Command.Attack(troop, tile)
      case 6 => Command.Found(troop)
      case 7 => Command.Improve(troop, dice.pick(s.rules.improvements).id)
      case 8 => dice.pick(Vector(Command.Fortify(troop), Command.Sleep(troop), Command.Wake(troop),
          Command.Automate(troop),
          Command.Skip(troop)))
      case 9 => if(dice.chance(10)) Command.Disband(troop) else Command.Skip(troop)
      case 10 | 11 => Command.Enqueue(city, dice.pick((s.rules.buildings ++ s.rules.troops).map(_.id) :+ "nothing"))
      case 12 => Command.Dequeue(city, dice.below(3))
      case 13 => Command.Rush(city)
      case 14 => Command.SetFocus(city, dice.pick(Focus.values.toIndexedSeq))
      case 15 => Command.Rename(city, dice.pick(Vector("", "Home", "x" * 40)))
      case 16 => Command.Research(dice.pick(s.rules.techs).id)
      case 17 => Command.DeclareWar(player)
      case 18 => dice.pick(Vector[Command](Command.Propose(player, dice.pick(Treaty.values.toIndexedSeq)),
          Command.Reply(player, dice.pick(Treaty.values.toIndexedSeq), dice.chance(50))))
      case _ => Command.EndTurn
    }
  }
  test("rivals are told nothing of what they have not seen") {
    val s = play(5, 25)((_, _) => ()).state
    s.nations.foreach { p =>
      val v = new PlayerView(s, p.id)
      s.grid.tiles.filterNot(v.knows).foreach { t =>
        assert(v.terrain(t).isEmpty && v.cover(t).isEmpty && v.yields(t) == Yields.none && v.cityAt(t).isEmpty &&
            v.troopsAt(t).isEmpty && v.ownerAt(t).isEmpty && !v.isLit(t) && v.improvementsAt(t).isEmpty &&
            !v.canFoundAt(t))
      }
      assert(v.foesSeen.forall(f => v.sees(f.tile)) && v.citiesKnown.forall(c => v.knows(c.tile)))
    }
    // What one does not see, one does not act upon: moving it changes nothing of what one does.
    val p = s.nations.find(x => x.alive && x.id != s.active).get.id
    val hidden = s.troops.values.find(t => t.owner != p && !s.visible(p)(t.tile)).get
    val moved = s.grid.within(hidden.tile, 6).find(t => !s.visible(p)(t) &&
        Movement.canStop(s, hidden.owner, s.kind(hidden), t)).get
    val other = s.copy(troops = s.troops.updated(hidden.id, hidden.copy(tile = moved)))
    if(other.light == s.light || s.kind(hidden).light == 0) assert(Ai.next(new PlayerView(s.copy(active = p),
        p)) == Ai.next(new PlayerView(other.copy(active = p), p)))
  }
}
