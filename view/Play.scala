package kindlemark
package core

import scala.util.control.NonFatal

import sgl.{Input, InputActions}
import sgl.engine.gameobject._
import sgl.engine.gameobject.render2d._
import sgl.engine.gameobject.render3d.Renderer
import sgl.engine.gameobject.spatial2d._
import kindlemark.game._
import sgl.geometry.Vec2
import sgl.ui.Interface
import sgl.engine.gameobject.ui.PainterSurface

enum Screen {
  case City(id: CityId)
  case Research, Nations, Help, Menu, Saves, Options, Ending
}

/** What cannot be left without an answer. */
enum Ask {
  case Offered(offer: Offer)
  case Met(player: PlayerId)
  case AtWar(by: PlayerId)
  /** Something that cannot be undone. */
  case Sure(question: String, yes: String, command: Command)
}

/** Something that has happened, and where. */
final case class News(icon: String, text: String, tile: Option[Tile])

/** What the one who is chosen could do. */
final case class Choice(troop: Troop, reach: Set[Tile], targets: Map[Tile, Forecast], sites: Vector[Tile])

/** What is under the pointer, for the one who is chosen. */
final case class Aim(tile: Tile, path: Vector[Tile], forecast: Option[Forecast])

/** What a turn should not end without. */
enum Need {
  case Study
  case Make(city: City)
  case Order(troop: Troop)
}
final case class Pending(need: Need, icon: String, text: String, go: () => Unit)

/** A game that is being played: what is looked at, and what is chosen. It
  * shows the game and passes on what the player wants, and decides nothing of it.
  */
final class Play(
    session: Session, val art: Art, val services: Services, val settings: Settings, renderer: Renderer,
    camera: CameraRig2D, guideAt: Int, val leave: () => Unit
)(using Scope) {
  /** The game as it is now. */
  def v: PlayerView = session.view
  val g: Grid = session.view.grid
  val controls = new Controls
  val eye = new Eye(g, camera)
  val effects = new Effects
  val figures = new Figures(g, art, eye, effects, () => settings.quick)
  val map = new MapView(g, art, renderer, settings, v)
  val guide = new Guide(this, guideAt)

  /** Screens that are open, one from another. */
  val open = new ScreenStack[Screen]
  def screen: Option[Screen] = open.top
  /** The size of the window, in pixels. */
  def screenSize: Vec2 = renderer.screenSize
  val asks = new PopupQueue[Ask]
  def ask: Option[Ask] = if(isBusy || over || figures.isBusy) None else asks.current
  var news = Vector.empty[News]
  var toast = ""
  var toastAge = 99f

  val surface: PainterSurface = art.newSurface()
  private val screens = new Screens(this)
  val ui: Interface = new Interface(Looks.theme, surface)(screens.layers)
  ui.onUse = () => services.play("click", 0.6f)
  def scale: Float = services.density * settings.scale
  def time: Float = effects.time

  private var selected: Option[TroopId] = None
  private var hovered: Option[Tile] = None
  /** The next tile that is clicked is where the chosen one is to go. */
  var aiming = false
  private var shownView: PlayerView = v
  private var waiting = false
  /** Won, lost, or no more. */
  private var over = false
  def isOver: Boolean = over

  // Begins where there is something of one's own.
  (v.myCities.headOption.map(_.tile) ++ v.myTroops.headOption.map(_.tile)).headOption.foreach { t =>
    eye.lookAt(t)
    eye.zoomTo(1.1f)
    eye.jump()
  }
  guide.update()

  /** Whether it is for others to act. */
  def isBusy: Boolean = session.isBusy
  def canUndo: Boolean = session.canUndo
  def say(text: String): Unit = { toast = text; toastAge = 0f; ui.changed() }

  // ------------------------------------------------------------- choosing

  def troop: Option[Troop] = selected.flatMap(v.troop)
  def mine: Option[Troop] = troop.filter(_.owner == v.me)
  def hover: Option[Tile] = hovered
  def hover_=(t: Option[Tile]): Unit = if(t != hovered) { hovered = t; ui.changed() }
  def select(t: Option[TroopId]): Unit = { selected = t; aiming = false; ui.changed() }

  // Worked out when asked for, and again once what it is about is another.
  private var choiceFor: (PlayerView, Option[TroopId]) = (null, None)
  private var choiceIs: Option[Choice] = None
  def choice: Option[Choice] = {
    if((choiceFor._1 ne v) || choiceFor._2 != selected) {
      choiceFor = (v, selected)
      choiceIs = mine.filter(_ => v.isActive).map { t =>
        val k = v.kind(t)
        val targets =
          if(t.acted || t.moves <= 0 || !k.isSoldier) Map.empty[Tile, Forecast]
          else v.grid.within(t.tile, k.range).flatMap(n => v.forecast(t, n).map(n -> _)).toMap
        Choice(t, v.reach(t).keySet, targets, if(k.founds) goodSites(t) else Vector.empty)
      }
    }
    choiceIs
  }
  private def goodSites(t: Troop): Vector[Tile] = v.sites(t.tile).foldLeft(Vector.empty[Tile]) { (all, n) =>
    if(all.size < 3 && all.forall(o => g.distance(o, n) >= Engine.Apart)) all :+ n else all
  }
  private var aimFor: (PlayerView, Option[TroopId], Option[Tile]) = (null, None, None)
  private var aimIs: Option[Aim] = None
  def aim: Option[Aim] = {
    if((aimFor._1 ne v) || aimFor._2 != selected || aimFor._3 != hovered) {
      aimFor = (v, selected, hovered)
      aimIs = for(c <- choice; t <- hovered if t != c.troop.tile) yield {
        val f = c.targets.get(t)
        Aim(t, if(f.nonEmpty || !v.knows(t)) Vector.empty else v.path(c.troop, t).getOrElse(Vector.empty), f)
      }
    }
    aimIs
  }
  /** Whether a plain click sends the one who is chosen there. */
  def canClickTo(t: Tile): Boolean = choice.exists { c =>
    aiming || c.targets.contains(t) || (c.reach(t) && !opensCity(t, c))
  }
  /** Cities open when they are clicked, except by those who could guard them. */
  private def opensCity(t: Tile, c: Choice): Boolean = v.cityAt(t).exists(_.owner == v.me) &&
    (!v.kind(c.troop).isSoldier || v.troopsAt(t).exists(o => v.kind(o).isSoldier))

  /** A click on the world: on someone, on a name, or else on the land. */
  def click(wx: Float, wy: Float): Unit = if(!isBusy) {
    val one = if(aiming) None else figures.at(wx, wy).find(t => t.owner == v.me && !selected.contains(t.id))
    val name = if(aiming) None else v.myCities.find(Plate.of(_, g, eye).contains(eye.near(wx), wy))
    if(one.nonEmpty) choose(one.get.id)
    else if(name.nonEmpty) openCity(name.get.id)
    else Geo.tile(g, wx, wy).foreach(clickLand)
  }
  private def choose(id: TroopId): Unit = { services.play("select", 0.5f); select(Some(id)) }
  private def clickLand(t: Tile): Unit = {
    val here = v.troopsAt(t).filter(_.owner == v.me)
    if(canClickTo(t)) act(t)
    else {
      aiming = false
      v.cityAt(t) match {
        case Some(c) if c.owner == v.me => openCity(c.id)
        case Some(c) if v.met.contains(c.owner) => show(Screen.Nations)
        // One after the other of those who stand there.
        case _ if here.nonEmpty => choose(here((here.indexWhere(x => selected.contains(x.id)) + 1) % here.size).id)
        case _ => select(v.troopsAt(t).headOption.map(_.id))
      }
    }
  }
  /** Where in the world a hint points. */
  def spot(p: Pointer): Option[(Float, Float)] = p match {
    case Pointer.Place(t) => Some((eye.nearX(t), Geo.y(g, t)))
    case Pointer.One(id) => figures.get(id).map(f => (f.x, f.y - 18f))
    case Pointer.Town(id) => v.city(id).map(Plate.of(_, g, eye)).map(b => (b.left + b.width / 2f,
        b.top + b.height / 2f))
    case _ => None
  }
  /** Sends the one who is chosen somewhere, to fight if there is a foe. */
  def act(t: Tile): Unit = mine.foreach { x =>
    if(!isBusy && t != x.tile) {
      aiming = false
      if(x.auto) { val _ = session.submit(Command.Wake(x.id)) }
      val attack = choice.exists(_.targets.contains(t))
      order(if(attack) Command.Attack(x.id, t) else Command.Move(x.id, t))
      if(!attack) services.play("march", 0.5f)
    }
  }
  /** Asks for something to be done, and tells why not. */
  def order(c: Command): Unit = if(!isBusy) session.submit(c) match {
    case Left(r) => say(r.reason)
    case Right(_) => followed()
  }
  def sure(question: String, yes: String, c: Command): Unit = tell(Ask.Sure(question, yes, c))
  def undo(): Unit = if(canUndo) { session.undo(); followed() }

  // ------------------------------------------------------------- screens

  def show(s: Screen): Unit = { open.open(s); opened() }
  /** Opens a screen from another, which one can go back to. */
  def enter(s: Screen): Unit = { open.push(s); opened() }
  def toggle(s: Screen): Unit = { open.toggle(s); opened() }
  def back(): Unit = { open.back(); opened() }
  def close(): Unit = { open.close(); opened() }
  /** Opens, or closes, the screen that has a key. */
  def screenKey(k: Input.Keys.Key): Boolean = {
    val found = k match {
      case Input.Keys.R => Some(Screen.Research)
      case Input.Keys.N => Some(Screen.Nations)
      case Input.Keys.H | Input.Keys.F1 => Some(Screen.Help)
      case Input.Keys.M => Some(Screen.Menu)
      case _ => None
    }
    found.foreach(toggle)
    found.nonEmpty
  }
  private def opened(): Unit = { aiming = false; ui.clearFocus(); ui.changed() }
  def openCity(id: CityId): Unit = v.city(id).foreach { c =>
    services.play("select", 0.5f)
    select(None)
    eye.lookAt(c.tile)
    show(Screen.City(id))
  }

  // --------------------------------------------------------------- turns

  /** Those who wait to be told what to do. */
  def idle: Vector[Troop] = v.myTroops.filter(t => t.moves > 0 && t.order.isEmpty && !t.auto)
  def next(): Unit = {
    val all = idle
    if(all.nonEmpty) {
      val i = all.indexWhere(t => selected.contains(t.id))
      val t =
        if(i >= 0) all((i + 1) % all.size)
        else all.minBy(t => (g.distance(t.tile, Geo.tile(g, wrap(eye.x), eye.y).getOrElse(t.tile)), t.id: Int))
      select(Some(t.id))
      eye.lookAt(t.tile)
    }
  }
  private def wrap(x: Float): Float = { val w = Geo.width(g); ((x % w) + w) % w }

  def pending: Option[Pending] =
    if(!v.isActive || isBusy) None
    else if(v.player.researching.isEmpty && v.techs.nonEmpty && v.myCities.nonEmpty)
      Some(Pending(Need.Study, "lore", "Choose what to study", () => show(Screen.Research)))
    else v.myCities.find(c => c.queue.isEmpty && v.products(c).nonEmpty) match {
      case Some(c) => Some(Pending(Need.Make(c), "craft", s"${c.name} makes nothing", () => openCity(c.id)))
      case None => idle.headOption.map { t =>
        val who = mine.filter(m => idle.exists(_.id == m.id)).getOrElse(t)
        Pending(Need.Order(who), Describe.icon(v.kind(who)), s"${v.kind(who).name} wait for orders", () => next())
      }
    }
  /** Goes to what is left to do, or else ends the turn. */
  def proceed(): Unit = if(!isBusy && v.isActive) pending.fold(endTurn())(_.go())
  def endTurn(): Unit = if(!isBusy && v.isActive) {
    news = Vector.empty
    select(None)
    services.play("turn", 0.5f)
    waiting = true
    order(Command.EndTurn)
  }
  private def turned(): Unit = {
    waiting = false
    services.music(if(v.isNight) "dark" else "lit")
    if(v.turn % 3 == 0) { val _ = save("Autosave") }
    ui.changed()
  }
  def save(name: String): Boolean =
    try { new Shelf(services).write(name, SavedGame(session.save, guide.index).write); true }
    catch { case NonFatal(_) => say("There is no room to save."); false }

  // ------------------------------------------------------------- showing

  /** After anything has been done: what has happened is seen, and heard. */
  private def followed(): Unit = {
    val before = shownView
    val events = session.takeEvents()
    new Showing(this, before, events).run()
    if(v ne shownView) {
      shownView = v
      map.show(v)
      if(selected.exists(id => v.troop(id).isEmpty)) selected = None
      guide.update()
      ui.changed()
    }
  }
  /** For when how the land is drawn has changed. */
  def redraw(): Unit = { map.show(v); ui.changed() }

  def update(dt: Float): Unit = {
    if(!ui.blocked) toastAge += dt
    val j = effects.shake
    if(j > 0f) eye.shake(effects.whim.around(j), effects.whim.around(j)) else eye.shake(0f, 0f)
    eye.update()
    effects.update(dt)
    figures.update(v, dt)
    if(isBusy && !over) {
      // As much as there is time for in a frame.
      val until = java.lang.System.nanoTime() + 9000000L
      while(session.isBusy && java.lang.System.nanoTime() < until) session.step()
      followed()
      if(!isBusy) ui.changed()
    }
    if(waiting && !isBusy) turned()
    updateAsks()
    if((v.ending.nonEmpty || !v.player.alive) && !over && !figures.isBusy) {
      over = true
      asks.clear()
      services.play(if(v.ending.exists(_.winner == v.me)) "win" else "lose", 0.9f)
      show(Screen.Ending)
    }
    guide.update()
    updateHint()
  }
  // What has to be answered: what one was told, and what others offer.
  private var told = Vector.empty[Ask]
  private var askShown: Option[Ask] = None
  private def updateAsks(): Unit = {
    asks.keep(told ++ v.offers.map(Ask.Offered(_)))
    if(ask != askShown) {
      askShown = ask
      ui.changed()
    }
  }
  /** Has something be answered before anything else. */
  def tell(a: Ask): Unit = if(!told.contains(a)) told :+= a
  def answered(a: Ask): Unit = { told = told.filterNot(_ == a); updateAsks() }

  // A hint that points where one does not look is looked for, once.
  private var hintShown: Option[Hint] = None
  def hint: Option[Hint] = hintShown
  private def updateHint(): Unit = {
    val now = if(ask.nonEmpty || v.ending.nonEmpty) None else guide.hint
    if(now != hintShown) {
      hintShown = now
      now.map(_.at).flatMap {
        case Pointer.Place(t) => Some(t)
        case Pointer.One(id) => v.troop(id).map(_.tile)
        case Pointer.Town(id) => v.city(id).map(_.tile)
        case _ => None
      }.foreach { t =>
        val (x, y) = (eye.toScreenX(eye.nearX(t)), eye.toScreenY(Geo.y(g, t)))
        val s = screenSize
        if(x < s.x * 0.28f || x > s.x * 0.9f || y < s.y * 0.15f || y > s.y * 0.75f) eye.lookAt(t)
      }
      ui.changed()
    }
  }
}

/** A game. */
final class PlayScene(make: Art => (Session, Int)) extends Scene {
  override def load(context: GameContext)(using scope: Scope): Unit = {
    val services = context.global[Services]
    val (session, guideAt) = make(context.global[Art])
    val camera = context.spawn2D("camera").attach(new Camera2D(_, Vec2(1280f, 720f))).attach(new CameraRig2D(_))
    val play = new Play(session, context.global[Art], services, context.global[Settings], context.engine.renderer,
        camera.get[CameraRig2D], guideAt,
      () => context.runtime.loadScene(new TitleScene))
    context.setGlobal(play)
    context.setGlobal(Bloom(0.28f, 0.9f))
    Input.setInputProcessor(play.controls, Set(InputActions.Back))
    scope.onDestroy(() => Input.clearInputProcessor())
    services.music(if(play.v.isNight) "dark" else "lit")
    context.addSystem(Stage.Update, PlaySystem)
    context.addSystem(Stage.Render, WorldRenderSystem)
    context.addSystem(Stage.Render, InterfaceRenderSystem)
  }
  override def pause(context: GameContext)(using Scope): Unit = {
    val play = context.global[Play]
    if(!play.isBusy) { val _ = play.save("Autosave") }
  }
}
