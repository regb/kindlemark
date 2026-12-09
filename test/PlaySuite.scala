package kindlemark

import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuite

import _root_.sgl.Input.{Keys, MouseButtons}
import kindlemark.core.{Ask, Pointer, Screen}
import kindlemark.game._

/** The game as it is played: by pointing at what is shown. */
class PlaySuite extends AnyFunSuite with BeforeAndAfterAll {
  // As much as on a usual screen, drawn at half its size.
  private val h = new Headless(680, 400)
  private def rules: Rules = h.art.rules
  private def p: core.Play = h.play
  private def v: PlayerView = h.play.v
  override def beforeAll(): Unit = {
    h.start()
    h.settings.scale = 0.5f
    h.settings.quick = true
  }
  override def afterAll(): Unit = h.stop()

  private def fresh(guide: Int = 99, seed: Long = 5): Unit = {
    h.open(Worlds.fresh(rules, seed), guide)
    h.play.eye.zoomTo(0.45f)
    h.step(5, 0.15)
  }
  private def settlers: Troop = v.myTroops.find(v.kind(_).founds).get
  private def founded(): Unit = {
    fresh()
    p.select(Some(settlers.id))
    h.step(2)
    h.clickKey("do:found")
    h.settle()
  }

  test("everything there is in the rules has a picture") {
    for(nation <- rules.nations.indices) assert(h.art.find("e_" + nation).nonEmpty &&
        h.art.find("leader" + nation).nonEmpty)
    rules.troops.foreach { k =>
      val cast = h.art.casts.of(k)
      assert(cast.walk.nonEmpty && (k.dark || cast.blow.nonEmpty || cast.craft), k.id)
      assert(k.gear.isEmpty || h.art.find("g_" + k.gear).nonEmpty, k.id)
    }
    (rules.buildings ++ rules.troops).foreach(x => assert(h.art.find(core.Describe.icon(x)).nonEmpty, x.id))
    rules.improvements.foreach(i => assert(h.art.find("r_" + i.id).nonEmpty, i.id))
    rules.resources.foreach(r => assert(h.art.find("f_" + r.id).nonEmpty, r.id))
  }

  /** Does what the guide says, by the arrow and nothing else. */
  private def follow(turns: Int): Vector[String] = {
    var said = Vector.empty[String]
    var n = 0
    while(!p.guide.isOver && v.turn <= turns && v.ending.isEmpty) {
      h.settle()
      p.ask match {
        case Some(_) => h.clickKey("yes")
        case None => p.hint match {
          case Some(hint) =>
            said :+= s"${v.turn}: ${hint.text}"
            if(sys.env.contains("NARRATE")) println(said.last)
            hint.at match {
              case Pointer.Part(key) =>
                assert(p.ui.boundsOfKey(key).nonEmpty,
                    s"The guide points at $key, which is not there: ${said.takeRight(6)}")
                h.clickKey(key)
              case Pointer.Nowhere => fail(s"The guide does not say where: ${said.takeRight(6)}")
              case place =>
                h.step(5, 0.15)
                h.clickSpot(place, if(hint.text.contains("right button")) MouseButtons.Right else MouseButtons.Left)
            }
          // It says nothing while others play.
          case None => ()
        }
      }
      n += 1
      assert(n < 600 && !(said.size > 12 && said.takeRight(12).distinct.size <= 2),
        s"The guide goes nowhere: ${said.takeRight(12).mkString("\n")}")
    }
    said
  }
  test("who does nothing but what the guide says gets through all of it") {
    for(seed <- Vector(5L, 6L, 7L)) {
      fresh(guide = 0, seed)
      val said = follow(60)
      assert(p.guide.isOver, s"seed $seed, turn ${v.turn}, lesson ${p.guide.index}:\n${said.takeRight(30).mkString("\n")}")
      info(s"seed $seed: over on turn ${v.turn}, ${v.myCities.size} cities, ${v.player.techs.size} techs, ${said.size} clicks")
      assert(v.myCities.size >= 2 && v.turn >= 10)
    }
  }
  test("the guide goes on from whatever one has done, and can be put away") {
    fresh(guide = 0)
    assert(p.guide.index == 0 && p.hint.nonEmpty)
    p.order(Command.Found(settlers.id))
    h.settle()
    assert(p.guide.index == 1)
    h.clickText("{~Hide the guide}")
    assert(p.guide.lesson.isEmpty && p.hint.isEmpty && !h.settings.guide)
    h.settings.guide = true
  }

  test("a click on what is outlined goes there, and anywhere else lets go") {
    fresh()
    val t = settlers
    h.clickSpot(Pointer.One(t.id), MouseButtons.Left)
    assert(p.mine.exists(_.id == t.id))
    // One after the other of those who stand there, by what is not any of them.
    val (x, y) = h.place(t.tile)
    h.click(x, y - 40f * p.eye.pixelsPerUnit)
    assert(p.mine.exists(_.id != t.id))
    val chosen = p.mine.get
    val to = p.choice.get.reach.filter(n => v.troopsAt(n).isEmpty).minBy(n => (v.grid.distance(n, chosen.tile), n: Int))
    h.clickTile(to)
    h.settle()
    assert(v.troop(chosen.id).get.tile == to)
    val far = v.grid.tiles.find(n => v.knows(n) && !p.canClickTo(n) && v.troopsAt(n).isEmpty).get
    h.clickTile(far)
    assert(p.mine.isEmpty)
  }
  test("the right button, or Go to, sends someone as far as it takes") {
    fresh()
    p.select(Some(settlers.id))
    h.step(2)
    val far = v.grid.within(settlers.tile, 4).filter(n => v.knows(n) && v.path(settlers, n).exists(_.size >= 3)).last
    h.clickTile(far, MouseButtons.Right)
    h.settle()
    assert(settlers.order.contains(Order.Goto(far)) || settlers.tile != far)
    fresh()
    p.select(Some(settlers.id))
    h.step(2)
    val from = settlers.tile
    h.clickKey("do:goto")
    assert(p.aiming)
    h.clickTile(far)
    h.settle()
    assert(!p.aiming && settlers.tile != from)
  }
  test("cities are opened, told what to make, and closed") {
    founded()
    val c = v.myCities.head
    h.move(350f, 60f)
    // By its name, or by its land; those in it are chosen by themselves.
    h.clickSpot(Pointer.Town(c.id), MouseButtons.Left)
    assert(p.screen.contains(Screen.City(c.id)))
    h.clickKey("close")
    val guard = v.troopsAt(c.tile).head
    h.clickSpot(Pointer.One(guard.id), MouseButtons.Left)
    assert(p.screen.isEmpty && p.mine.exists(_.id == guard.id))
    h.key(Keys.Escape)
    val (x, y) = h.place(c.tile)
    h.click(x - 33f * p.eye.pixelsPerUnit, y)
    assert(p.screen.contains(Screen.City(c.id)))
    h.clickKey("make:worker")
    h.clickKey("make:scout")
    assert(v.city(c.id).get.queue == Vector("worker", "scout"))
    h.clickKey("close")
    assert(p.screen.isEmpty)
  }
  test("the big button leads through all that is left, then ends the turn") {
    founded()
    var n = 0
    while(v.turn == 1 && n < 20) {
      h.clickKey("next")
      h.settle()
      p.screen match {
        case Some(Screen.City(_)) => h.clickKey("make:scout"); h.clickKey("close")
        case Some(Screen.Research) => h.clickKey("tech:storage"); h.clickKey("close")
        case _ => if(p.mine.nonEmpty) h.key(Keys.Space)
      }
      n += 1
    }
    assert(v.turn == 2 && n <= 8 && v.player.researching.nonEmpty)
  }
  test("what was done can be taken back") {
    founded()
    val w = v.myTroops.find(v.kind(_).builds).get
    p.select(Some(w.id))
    h.step(2)
    val to = p.choice.get.reach.find(n => v.sees(n) &&
        v.grid.neighbors(n).forall(x => v.grid.within(x, 2).forall(v.knows))).orElse(
      p.choice.get.reach.headOption).get
    h.clickTile(to, MouseButtons.Right)
    h.settle()
    if(p.canUndo) {
      h.key(Keys.Z)
      h.settle()
      assert(v.troop(w.id).get.tile == w.tile)
    }
    p.order(Command.Skip(w.id))
    assert(p.canUndo)
    h.key(Keys.Z)
    assert(v.troop(w.id).get.moves > 0)
  }

  test("while a screen is open, nothing reaches the land or the turn") {
    founded()
    h.key(Keys.M)
    assert(p.screen.contains(Screen.Menu))
    val (x, y) = (p.eye.x, v.turn)
    h.key(Keys.Enter)
    h.key(Keys.Tab)
    h.click(150f, 250f)
    assert(p.eye.x == x && v.turn == y && p.mine.isEmpty && p.screen.contains(Screen.Menu))
    h.key(Keys.R)
    assert(p.screen.contains(Screen.Research))
    h.key(Keys.Escape)
    assert(p.screen.isEmpty)
  }
  test("what has to be answered is over everything, the guide too, and Enter does not go past it") {
    h.open(Worlds.grown(rules, 30), 0)
    h.step(30)
    val o = v.met.head
    p.show(Screen.Nations)
    p.tell(Ask.Met(o))
    h.step(3)
    assert(p.ui.layerNames.last == "ask" && !p.ui.layerNames.contains("guide") && p.ui.blocked)
    val turn = v.turn
    h.key(Keys.Enter)
    h.key(Keys.Escape)
    assert(v.turn == turn && p.ask.contains(Ask.Met(o)) && p.screen.contains(Screen.Nations))
    h.clickKey("yes")
    assert(p.ask.isEmpty)
  }
  test("the guide is over the screen it speaks of") {
    fresh(guide = 1)
    p.order(Command.Found(settlers.id))
    h.settle()
    p.openCity(v.myCities.head.id)
    h.step(4)
    assert(p.ui.layerNames == Vector("hud", "toast", "screen", "guide", "pointer"))
    assert(p.ui.boundsOfKey("make:scout").nonEmpty)
  }
  test("war is only declared once one is sure") {
    h.open(Worlds.grown(rules, 30))
    h.step(30)
    val o = v.met.find(!v.atWar(_)).get
    p.sure("Declare war?", "Declare war", Command.DeclareWar(o))
    h.step(3)
    h.clickText("No")
    assert(!v.atWar(o))
    p.sure("Declare war?", "Declare war", Command.DeclareWar(o))
    h.step(3)
    h.clickKey("yes")
    assert(v.atWar(o))
  }

  test("a game is saved, left, and gone on with") {
    founded()
    val city = v.myCities.head
    h.key(Keys.M)
    h.clickText("Save")
    h.step(3)
    h.clickText("Save")
    h.step(3)
    val saved = new core.Shelf(h.services).names
    assert(saved.nonEmpty)
    h.load(new core.TitleScene)
    h.step(5)
    h.clickTitle("Continue")
    h.step(20)
    assert(v.myCities == Vector(city))
    h.services.write("game:broken", "nonsense")
    assert(core.SavedGame.read("nonsense").isEmpty)
  }
  test("a game is begun from the title") {
    h.load(new core.TitleScene)
    h.step(5)
    h.clickTitle("New game")
    h.step(5)
    h.clickTitle("Small")
    h.clickTitle("1")
    h.clickTitle("Begin")
    h.step(20)
    assert(v.options.width == 32 && v.options.rivals == 1 && v.turn == 1 && p.guide.index == 0)
  }
  test("a game that has been won says so") {
    h.open(Worlds.finished(rules))
    h.settle()
    assert(p.screen.contains(Screen.Ending))
    h.key(Keys.Escape)
    assert(p.screen.contains(Screen.Ending))
    h.clickText("Look around")
    h.step(5)
    assert(p.screen.isEmpty)
    h.key(Keys.Enter)
    assert(p.screen.isEmpty)
  }

  test("whatever is pressed, nothing breaks") {
    h.open(Worlds.grown(rules, 35))
    h.step(20)
    val w = new core.Whim(9)
    val keys = Vector(Keys.Enter, Keys.Enter, Keys.Enter, Keys.Tab, Keys.Space, Keys.Escape, Keys.R, Keys.N, Keys.H,
        Keys.M, Keys.Y, Keys.G,
      Keys.B, Keys.A, Keys.F, Keys.X, Keys.Z, Keys.C, Keys.Num1)
    for(_ <- 1 to 300 if h.playing) {
      if(w.chance(0.5f)) h.key(w.pick(keys))
      else {
        val (x, y) = (w.unit() * 680f, w.unit() * 400f)
        // The menu leaves the game.
        if(!p.screen.contains(Screen.Menu)) h.click(x, y, if(w.chance(0.3f)) MouseButtons.Right else MouseButtons.Left)
        else h.key(Keys.Escape)
      }
    }
    h.settle()
    assert(v.turn >= 35)
  }
}
