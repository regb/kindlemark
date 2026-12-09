package kindlemark.game

import org.scalatest.funsuite.AnyFunSuite

/** The rules, one at a time, on small worlds made for it. */
class RulesSuite extends AnyFunSuite {
  import Fixtures._

  test("rules that do not hang together are refused, with all that is wrong") {
    assert(rules.problems.isEmpty)
    val text = new String(java.nio.file.Files.readAllBytes(java.nio.file.Paths.get("assets/text/game.json")), "UTF-8")
    val e = intercept[Rules.Broken](Rules.read(text.replace("\"tech\": \"archery\"",
        "\"tech\": \"archerie\"").replace("\"after\": \"granary\"", "\"after\": \"barn\"")))
    assert(e.getMessage.contains("archerie") && e.getMessage.contains("barn"))
    assert(intercept[Rules.Broken](Rules.read(text.replace("\"wins\": true",
        "\"wins\": false"))).getMessage.contains("wins"))
  }
  test("distances and discs agree with walking, across the seam too") {
    val g = new Grid(12, 9)
    for(a <- Vector(0, 17, 53, 100).map(Tile(_))) {
      val d = scala.collection.mutable.Map(a -> 0)
      val open = scala.collection.mutable.Queue(a)
      while(open.nonEmpty) { val t = open.dequeue(); g.neighbors(t).foreach(n => if(!d.contains(n)) { d(n) = d(t) +
          1; open.enqueue(n) }) }
      g.tiles.foreach(b => assert(g.distance(a, b) == d(b) && g.distance(b, a) == d(b)))
      for(r <- 0 to 4) assert(g.within(a, r).toSet == d.filter(_._2 <= r).keySet &&
          g.within(a, r) == g.within(a, r).sortBy(d))
    }
  }
  test("moving costs moves, rough land more, and stops where it is blocked") {
    val g = new Grid(24, 14)
    val rough = g.at(7, 5).get
    val s0 = flat(cover = Map((rough: Int) -> "oldwood"), terrain = Map((g.at(9, 5).get: Int) -> "torbase"))
    val (s1, scout) = s0.put(A, "scout", s0.at(5, 5))
    val o = s1.run(A, Command.Move(scout, s1.at(7, 5)))
    assert(o.state.troops(scout).tile == s1.at(7, 5) && o.state.troops(scout).moves == 0)
    assert(o.events.contains(Event.Moved(scout, Vector(s1.at(5, 5), s1.at(6, 5), s1.at(7, 5)))))
    assert(s1.refusal(A, Command.Move(scout, s1.at(9, 5))) == "There is no way there.")
    assert(o.state.refusal(A, Command.Move(scout, s1.at(8, 5))).contains("this turn"))
    assert(s1.refusal(B, Command.Move(scout, s1.at(6, 5))) == "It is not your turn.")
  }
  test("a long way is gone along turn after turn") {
    val (s1, id) = peopled().put(A, "warrior", flat().at(2, 5))
    val to = s1.at(7, 5)
    var s = s1.run(A, Command.Move(id, to)).state
    assert(s.troops(id).tile == s.at(4, 5) && s.troops(id).order.contains(Order.Goto(to)))
    s = s.round(A)
    assert(s.troops(id).tile == s.at(6, 5))
    s = s.round(A)
    assert(s.troops(id).tile == to && s.troops(id).order.isEmpty && s.troops(id).moves == 1)
  }
  test("whoever sees a foe on the way stops") {
    val (s1, id) = flat().put(A, "scout", flat().at(5, 5))
    val to = s1.at(8, 5)
    assert(s1.run(A, Command.Move(id, to)).state.troops(id).tile == to)
    val (s2, _) = s1.put(Dark, "wisp", s1.at(9, 5))
    assert(!s2.visible(A)(s2.at(9, 5)))
    val met = s2.run(A, Command.Move(id, to)).state.troops(id)
    assert(met.tile == s2.at(6, 5) && met.moves == 2)
    // One that was in sight already does not.
    val (s3, _) = s1.put(Dark, "wisp", s1.at(5, 7))
    assert(s3.run(A, Command.Move(id, to)).state.troops(id).tile == to)
  }
  test("one soldier and one civilian share a tile, and no more") {
    val (s1, a) = flat().put(A, "warrior", flat().at(4, 4))
    val (s2, b) = s1.put(A, "warrior", s1.at(5, 4))
    val (s3, w) = s2.put(A, "worker", s2.at(5, 5))
    assert(s3.refusal(A, Command.Move(b, s3.at(4, 4))) == "There is no way there.")
    val s4 = s3.run(A, Command.Move(w, s3.at(5, 4))).state
    assert(s4.troopsAt(s4.at(5, 4)).size == 2 && s4.troops.contains(a))
    // One goes through one's own, to stop behind them.
    assert(s3.run(A, Command.Move(b, s3.at(3, 4))).state.troops(b).tile == s3.at(3, 4))
  }
  test("cities are founded apart from each other, and light their land") {
    val (s1, id) = flat().put(A, "settler", flat().at(5, 5))
    val s2 = s1.run(A, Command.Found(id)).state
    val c = s2.citiesOf(A).head
    assert(c.name == "Emberwick" && c.capitalOf.contains(A) && !s2.troops.contains(id))
    assert(s2.grid.tiles.count(t => s2.ownerAt(t).contains(A)) == 19 && s2.light.isLit(s2.at(7, 5)) &&
        !s2.light.isLit(s2.at(8, 5)))
    val (s3, other) = s2.put(A, "settler", s2.at(8, 5))
    assert(s3.refusal(A, Command.Found(other)) == "Cities are at least 4 tiles apart.")
    val (s4, foreign) = s2.put(B, "settler", s2.at(7, 5))
    assert(Engine.siteRefusal(s4, B, s4.at(7, 5)).exists(_.reason == "That land is not ours.") &&
        s4.troops.contains(foreign))
  }
  test("only lit land is worked, and at night there is less of it") {
    val (s1, c) = flat().found(A, flat().at(8, 6), _.copy(population = 12))
    assert(CityAccount.workable(s1, s1.cities(c)).size > 18)
    val night = s1.copy(turn = Clock.Day + 1)
    assert(night.isNight && CityAccount.workable(night, night.cities(c)).size < CityAccount.workable(s1,
        s1.cities(c)).size)
    // Whose land it is stays.
    assert(s1.grid.tiles.forall(t => s1.ownerAt(t) == night.ownerAt(t)))
  }
  test("some techs make improvements better") {
    val (s1, _) = flat().found(A, flat().at(8, 6))
    val farm = s1.at(9, 6)
    val s2 = s1.copy(improvements = s1.improvements.updated(farm, "terrace"))
    assert(CityAccount.tileYields(s1, farm).food == 2 && CityAccount.tileYields(s2, farm).food == 3)
    assert(CityAccount.tileYields(s2.knowing(A, "irrigation"), farm).food == 4)
    assert(CityAccount.tileYields(s2.knowing(B, "irrigation"), farm).food == 3)
  }
  test("a lamp post beside our land brings more of it, and shines through the night") {
    val (s1, c) = peopled().found(A, flat().at(8, 6))
    val edge = s1.at(11, 6)
    val (s2, w) = s1.knowing(A, "lamps").put(A, "worker", edge)
    assert(s2.ownerAt(edge).isEmpty)
    assert(s2.refusal(A, Command.Improve(w, "terrace")) == "That land is not ours.")
    var s = s2.run(A, Command.Improve(w, "beacon")).state
    for(_ <- 1 to 3) s = s.round(A)
    assert(s.improvements.get(edge).contains("beacon") && s.ownerAt(s.at(13, 6)).contains(A) &&
        s.light.cityAt(s.at(13, 6)).contains(c))
    val night = s.copy(turn = Clock.Day + 2)
    assert(night.light.isLit(s.at(13, 6)))
    // Far from any land of ours it would light nothing.
    val (s3, far) = s1.knowing(A, "lamps").put(A, "worker", s1.at(16, 6))
    assert(s3.refusal(A, Command.Improve(far, "beacon")) == "That land is not ours.")
  }
  test("cities grow, starve, and make what is in their queue") {
    val (s1, c) = peopled().found(A, flat().at(8, 6), _.copy(food = 14, queue = Vector("warrior", "settler")))
    val s2 = s1.round(A)
    assert(s2.cities(c).population == 2)
    val (s3, hungry) = peopled((0 until 24 * 14).map(_ -> "cinder").toMap).found(A, flat().at(8, 6),
        _.copy(population = 6))
    assert(s3.round(A).cities(hungry).population == 5)
    var s = s1
    var turns = 0
    while(s.troopsOf(A).size == 1 && turns < 40) { s = s.round(A); turns += 1 }
    assert(s.troopsOf(A).map(_.kind) == Vector("settler", "warrior") && s.cities(c).queue == Vector("settler"))
  }
  test("what cannot be made yet says why, and what is finished at once is paid for") {
    val (s1, c) = flat().found(A, flat().at(8, 6))
    assert(s1.refusal(A, Command.Enqueue(c, "archer")) == "Needs Archery.")
    assert(s1.refusal(A, Command.Enqueue(c, "boat")) == "Needs Sailing.")
    assert(s1.knowing(A, "sailing").refusal(A, Command.Enqueue(c, "boat")) == "The city is not on water.")
    assert(s1.knowing(A, "mining", "bronze", "iron").refusal(A, Command.Enqueue(c, "forge")) == "Needs Workshop.")
    assert(s1.refusal(A, Command.Rush(c)) == "Nothing is being made.")
    val s2 = s1.run(A, Command.Enqueue(c, "warrior")).state
    val price = rules.troop("warrior").cost * 3 + 10
    assert(s2.refusal(A, Command.Rush(c))== s"That costs $price gold.")
    val rich = s2.copy(players = s2.players.updated(A, s2.player(A).copy(gold = 100)))
    val s3 = rich.run(A, Command.Rush(c)).state
    assert(s3.player(A).gold == 100 - price && s3.troopsOf(A).size == 1 && s3.cities(c).queue.isEmpty)
  }
  test("techs are found one after the other") {
    val (s1, _) = peopled().found(A, flat().at(8, 6), _.copy(population = 5))
    assert(s1.refusal(A, Command.Research("bronze")) == "Needs Mining.")
    var s = s1.run(A, Command.Research("mining")).state
    for(_ <- 1 to 12 if !s.player(A).techs("mining")) s = s.round(A)
    assert(s.player(A).techs("mining") && s.player(A).researching.isEmpty &&
        s.refusal(A, Command.Research("bronze")).isEmpty)
    assert(s.refusal(A, Command.Research("mining")) == "That is known.")
  }
  test("a forecast is what a fight comes to, give or take a fifth, and tells why") {
    val (s0, _) = flat().wars(A, B).found(A, flat().at(8, 6))
    val (s1, a) = s0.put(A, "swordsman", s0.at(8, 5))
    val (s2, b) = s1.put(B, "warrior", s1.at(9, 5))
    val f = Battle.forecast(s2, s2.troops(a), s2.at(9, 5)).get
    assert(f.dealt > f.taken && f.forDefense.isEmpty && f.forAttack.isEmpty)
    for(seed <- 1L to 30L) {
      val o = s2.copy(seed = seed).run(A, Command.Attack(a, s2.at(9, 5)))
      val dealt = 100 - o.state.troops.get(b).fold(0)(_.health)
      val taken = 100 - o.state.troops(a).health
      assert(dealt >= f.dealt * 80 / 100 && dealt <= f.dealt * 120 / 100 && taken >= f.taken * 80 / 100 &&
          taken <= f.taken * 120 / 100)
    }
    // Away from any light one fights worse, and behind trees one is safer.
    val wood = flat(cover = Map((flat().at(20, 5): Int) -> "oldwood")).wars(A, B)
    val (w1, x) = wood.put(A, "swordsman", wood.at(19, 5))
    val (w2, _) = w1.put(B, "warrior", w1.at(20, 5))
    val g = Battle.forecast(w2, w2.troops(x), w2.at(20, 5)).get
    assert(g.forAttack == Vector(Reason("In the dark", -25)) && g.forDefense.contains(Reason("Forest", 25)))
  }
  test("what cannot be attacked says why") {
    val (s1, a) = flat().meets(A, B).put(A, "warrior", flat().at(8, 5))
    val (s2, _) = s1.put(B, "warrior", s1.at(9, 5))
    val (s3, w) = s2.put(A, "worker", s2.at(8, 6))
    assert(s3.refusal(A, Command.Attack(a, s3.at(9, 5))) == "There is no foe there.")
    assert(s3.refusal(A, Command.Attack(a, s3.at(12, 5))) == "That is too far.")
    assert(s3.wars(A, B).refusal(A, Command.Attack(w, s3.at(9, 5))) == "They do not fight.")
    assert(s3.wars(A, B).refusal(A, Command.Attack(a, s3.at(9, 5))).isEmpty)
  }
  test("a city whose walls are down and that nobody holds is taken; the last one ends a nation") {
    val (s0, _) = flat().wars(A, B).found(A, flat().at(4, 6))
    val (s1, c) = s0.found(B, s0.at(12, 6),
        _.copy(health = 1, population = 3, buildings = scala.collection.immutable.SortedSet("granary", "walls")))
    val (s2, a) = s1.put(A, "swordsman", s1.at(11, 6))
    val o = s2.run(A, Command.Attack(a, s2.at(12, 6)))
    val city = o.state.cities(c)
    assert(city.owner == A && city.population == 2 && city.buildings == Set("granary") &&
        o.state.troops(a).tile == city.tile)
    assert(!o.state.player(B).alive && o.state.ending.contains(Ending(A, Victory.Conquest)) &&
        o.events.contains(Event.Taken(c, B, A)))
    assert(o.state.refusal(A, Command.EndTurn) == "The game is over.")
    // With a soldier within, it is not.
    val (s3, _) = s1.put(B, "swordsman", s1.at(12, 6))
    val (s4, x) = s3.put(A, "swordsman", s3.at(11, 6))
    assert(s4.run(A, Command.Attack(x, s4.at(12, 6))).state.cities(c).owner == B)
  }
  test("workers are taken by nations, and not spared by the dark") {
    val (s1, a) = flat().wars(A, B).put(A, "warrior", flat().at(8, 5))
    val (s2, w) = s1.put(B, "worker", s1.at(9, 5))
    val s3 = s2.run(A, Command.Attack(a, s2.at(9, 5))).state
    assert(s3.troops(w).owner == A && s3.troops(a).tile == s3.at(9, 5))
    val (d1, dark) = flat().put(Dark, "wisp", flat().at(8, 5))
    val (d2, v) = d1.put(B, "worker", d1.at(9, 5))
    assert(!d2.copy(active = Dark).run(Dark, Command.Attack(dark, d2.at(9, 5))).state.troops.contains(v))
  }
  test("the dark comes at night, out of the light, and burns by day") {
    val (s1, c) = peopled().found(A, flat().at(8, 6))
    val night = s1.copy(turn = Clock.Day + 1)
    val dark = night.run(A, Command.EndTurn).state.run(B, Command.EndTurn).state
    assert(dark.active == Dark && dark.troopsOf(Dark).nonEmpty &&
        dark.troopsOf(Dark).forall(t => !dark.light.isLit(t.tile)))
    val (d1, inLight) = s1.put(Dark, "wisp", s1.at(9, 6))
    val (d2, outside) = d1.put(Dark, "wisp", s1.at(18, 6))
    val day = d2.run(A, Command.EndTurn).state.run(B, Command.EndTurn).state
    assert(day.troops(inLight).health == 50 && day.troops(outside).health == 85 && day.cities.contains(c))
  }
  test("at night one sees no further than one's lamps") {
    val (s1, id) = flat().put(A, "warrior", flat().at(8, 6))
    assert(s1.visible(A).size == 19 && s1.copy(turn = Clock.Day + 1).visible(A).size == 7)
    val (s2, scout) = flat().put(A, "scout", flat().at(8, 6))
    assert(s2.copy(turn = Clock.Day + 1).visible(A).size == 7 && s2.troops.contains(scout) && s1.troops.contains(id))
  }
  test("treaties are offered and answered; war ends trade, and peace brings a truce") {
    val (s0, _) = flat().meets(A, B).found(A, flat().at(4, 6))
    val (s1, c) = s0.found(B, s0.at(14, 6))
    val offered = s1.run(A, Command.Propose(B, Treaty.Trade)).state
    assert(offered.refusal(A, Command.Propose(B, Treaty.Trade)) == "They have yet to answer.")
    val trading = offered.run(A, Command.EndTurn).state.run(B, Command.Reply(A, Treaty.Trade, accept = true)).state
    assert(trading.relation(A, B).exists(_.trade) && trading.account(c).trade == 1)
    val war = trading.run(B, Command.DeclareWar(A)).state
    assert(war.atWar(A, B) && !war.relation(A, B).get.trade)
    assert(war.refusal(B, Command.Propose(A, Treaty.Trade)) == "We are at war.")
    val asked = war.run(B, Command.Propose(A, Treaty.Peace)).state
    val back = asked.run(B, Command.EndTurn).state.run(Dark, Command.EndTurn).state
    val peace = back.run(A, Command.Reply(B, Treaty.Peace, accept = true)).state
    assert(!peace.atWar(A, B) && peace.refusal(A, Command.DeclareWar(B)).startsWith("There is a truce"))
    assert(s1.refusal(A, Command.DeclareWar(Dark)) == "We do not know them.")
  }
  test("who offers what has been offered agrees to it") {
    val s = peopled().meets(A, B).run(A, Command.Propose(B, Treaty.Trade)).state.run(A, Command.EndTurn).state.run(B,
        Command.Propose(A, Treaty.Trade)).state
    assert(s.offers.isEmpty && s.relation(A, B).exists(_.trade))
  }
  test("soldiers who are not paid go home") {
    var s = peopled().found(A, flat().at(8, 6))._1
    for(i <- 0 until 10) s = s.put(A, "warrior", s.at(2 + i, 2))._1
    val after = s.round(A)
    assert(after.player(A).gold == 0 && after.troopsOf(A).count(_.kind == "warrior") == 9)
  }
  test("the Great Lantern wins, in three parts, which may be in different cities") {
    val (s0, a) = flat().knowing(A, rules.techs.map(_.id)*).found(A, flat().at(4, 6),
        _.copy(buildings = scala.collection.immutable.SortedSet("lanternframe", "lanternlens")))
    val (s1, b) = s0.found(A, s0.at(14, 6))
    val (s2, _) = s1.found(B, s1.at(14, 12))
    assert(s2.refusal(A, Command.Enqueue(b, "lanternframe")) == "Another of our cities has it.")
    val s3 = s2.run(A, Command.Enqueue(b, "lanternflame")).state
    assert(s3.refusal(A, Command.Enqueue(a, "lanternflame")) == "Another of our cities has it.")
    val rich = s3.copy(players = s3.players.updated(A, s3.player(A).copy(gold = 2000)))
    assert(rich.run(A, Command.Rush(b)).state.ending.contains(Ending(A, Victory.Lantern)))
  }
  test("when the turns are over the best score wins") {
    val (s0, _) = flat().found(A, flat().at(4, 6))
    val (s1, _) = s0.found(B, s0.at(14, 6), _.copy(population = 9))
    val last = s1.copy(turn = s1.options.turns)
    val over = last.round(A)
    assert(over.ending.contains(Ending(B, Victory.Score)))
  }
  test("what has been done is taken back, unless it has told something") {
    val s = Session(game(1))
    val settler = s.state.troopsOf(s.me).find(t => t.kind == "settler").get
    assert(!s.canUndo && s.submit(Command.Sleep(settler.id)).isRight && s.canUndo)
    s.undo()
    assert(s.state.troops(settler.id).order.isEmpty && s.journal.isEmpty)
    assert(s.submit(Command.Found(settler.id)).isRight)
    assert(s.submit(Command.Move(settler.id, settler.tile)).isLeft)
    val _ = s.submit(Command.EndTurn)
    assert(!s.canUndo && s.isBusy)
    // Chance is not asked twice.
    val (f1, a) = flat().wars(A, B).put(A, "warrior", flat().at(8, 5))
    val (f2, _) = f1.put(B, "warrior", f1.at(9, 5))
    val fight = Session(f2)
    assert(fight.submit(Command.Sleep(a)).isRight && fight.canUndo)
    assert(fight.submit(Command.Attack(a, f2.at(9, 5))).isRight && !fight.canUndo)
  }
  test("what cannot be read says so") {
    assert(intercept[Codec.Unreadable](Codec.read(rules, "{}")).getMessage.contains("version"))
    assert(intercept[Codec.Unreadable](Codec.read(rules, "not a game")).getMessage.nonEmpty)
    val text = Codec.write(game(1))
    assert(intercept[Codec.Unreadable](Codec.read(rules,
        text.replace("\"kind\":\"settler\"", "\"tile\":0,\"kindx\":\"settler\""))).getMessage.nonEmpty)
  }
  test("maps have room for everyone, with starts about as good as each other") {
    for(seed <- 1L to 12L) {
      val s = game(seed)
      assert(s.nations.forall(p => s.troopsOf(p.id).map(_.kind).sorted == Vector("settler", "warrior", "worker")) &&
          faults(s).isEmpty)
      assert(s.nations.forall(p => Engine.refusal(s.copy(active = p.id), p.id,
          Command.Found(s.troopsOf(p.id).find(_.kind == "settler").get.id)).isEmpty))
    }
  }
  test("workers and scouts go about their work by themselves, until they are woken") {
    val (s0, worker) = flat().found(A, flat().at(8, 6))._1.put(A, "worker", flat().at(8, 6))
    val (s1, warrior) = s0.found(B, s0.at(20, 6))._1.put(A, "warrior", s0.at(9, 6))
    assert(s1.refusal(A, Command.Automate(warrior)).nonEmpty)
    val s = Session(s1)
    assert(!s.isBusy && s.submit(Command.Automate(worker)).isRight)
    assert(s.isBusy && s.submit(Command.Automate(worker)).isLeft)
    while(s.isBusy) s.step()
    assert(s.state.active == A && s.refusals == 0 && !s.canUndo)
    var rounds = 0
    while(s.state.improvements.isEmpty && rounds < 12) {
      assert(s.submit(Command.EndTurn).isRight)
      while(s.isBusy) s.step()
      rounds += 1
    }
    assert(s.state.improvements.nonEmpty && s.refusals == 0 && s.state.troops(worker).auto)
    assert(Codec.read(rules, s.save).troops(worker).auto)
    assert(s.submit(Command.Wake(worker)).isRight && !s.state.troops(worker).auto && !s.isBusy)
  }
  test("one only hears of what one has seen, or what concerns one") {
    val base = peopled().found(A, flat().at(4, 4))._1.found(B, flat().at(16, 4))._1
    val (s, hidden) = base.put(B, "warrior", base.at(18, 4))
    def heard(by: PlayerId, c: Command, p: PlayerId): Vector[Event] = {
      val o = s.run(by, c)
      o.events.filter(Witness(s, o.state, p, _))
    }
    val move = Command.Move(hidden, s.at(19, 4))
    assert(s.copy(active = B).run(B, move).events.nonEmpty)
    val t = s.copy(active = B)
    val o = t.run(B, move)
    assert(o.events.filter(Witness(t, o.state, A, _)).isEmpty && o.events.forall(Witness(t, o.state, B, _)))
    assert(heard(A, Command.EndTurn, B).contains(Event.TurnBegan(B)) &&
      !heard(A, Command.EndTurn, A).contains(Event.TurnBegan(B)))
    // What others learn is theirs to know; great works are heard of by all who know them.
    val c = s.citiesOf(B).head.id
    assert(!Witness(s, s, A, Event.Discovered(B, "mining")) && Witness(s, s, B, Event.Discovered(B, "mining")))
    assert(!Witness(s, s, A, Event.Made(c, "lanternframe")))
    val met = s.meets(A, B)
    assert(Witness(met, met, A, Event.Made(c, "lanternframe")) && !Witness(met, met, A, Event.Made(c, "granary")))
  }
  test("rivals can be held back, and people cannot") {
    val s = flat().found(A, flat().at(4, 4))._1.found(B, flat().at(16, 4))._1
    val gentle = s.copy(options = s.options.copy(rivalPercent = 50))
    val (a, b) = (s.citiesOf(A).head.id, s.citiesOf(B).head.id)
    assert(gentle.account(a).total == s.account(a).total)
    assert(gentle.account(b).total.production == s.account(b).total.production / 2 &&
      gentle.account(b).total.food == s.account(b).total.food)
  }
}
