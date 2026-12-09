package kindlemark
package core

import sgl.{Input, InputActions}
import sgl.Input.Keys
import sgl.engine.gameobject._
import sgl.engine.gameobject.render2d._
import kindlemark.game.{Codec, Options, Session}
import sgl.ui._
import sgl.engine.gameobject.ui.PainterSurface

/** Where one begins: an interface over a picture. */
final class TitleScene extends Scene {
  private val t = Looks.theme
  private val controls = new Controls
  private var context: GameContext = null
  private var services: Services = null
  private var settings: Settings = null
  private var art: Art = null
  private var surface: PainterSurface = null
  private var ui: Interface = null
  private var time = 0f

  private var page = "main"
  private var failure = ""
  private var nation = 0
  private var rivals = 3
  private var size = 1
  private var rivalLevel = 0
  private var seed = 0L

  private def scale: Float = services.density * settings.scale
  /** The middle of a text on the screen, in pixels. */
  def find(text: String): Option[(Float, Float)] =
    ui.boundsOfText(text).map { case Bounds(x, y, w, h) => ((x + w / 2f) * scale, (y + h / 2f) * scale) }

  override def load(loaded: GameContext)(using scope: Scope): Unit = {
    context = loaded
    services = loaded.global[Services]
    settings = loaded.global[Settings]
    art = loaded.global[Art]
    surface = art.newSurface()
    ui = new Interface(t, surface)(Vector(Layer("title", root,
        close = if(page == "main") None else Some(() => go("main")))))
    ui.onUse = () => services.play("click", 0.6f)
    seed = services.seed()
    services.music("title")
    Input.setInputProcessor(controls, Set(InputActions.Back))
    scope.onDestroy(() => Input.clearInputProcessor())
    loaded.addSystem(Stage.Update, new GameSystem {
      override val id: SystemId = SystemId("kindlemark.title")
      override def run(c: GameContext)(using Scope): Unit = update(c.dt)
    })
    loaded.addSystem(Stage.Render, new GameSystem {
      override val id: SystemId = SystemId("kindlemark.title.draw")
      override def run(c: GameContext)(using Scope): Unit = c.global[Render2D].screen(0) { p =>
        backdrop(p)
        surface.paint(p)(ui.draw())
      }
    })
  }
  private def update(dt: Float): Unit = {
    val s = scale
    surface.scale = s
    time += dt
    services.updateAudio(dt, settings)
    controls.take().foreach {
      case Act.Press(x, y, 0) => val _ = ui.pointerDown(x / s, y / s)
      case Act.Move(x, y) => val _ = ui.pointerMoved(x / s, y / s)
      case Act.Release(x, y, 0) => val _ = ui.pointerUp(x / s, y / s)
      case Act.Wheel(n, x, y) => val _ = ui.wheel(n, x / s, y / s)
      case Act.Key(k) => val _ = ui.keyDown(k, controls.shift)
      case Act.Repeat(k) => val _ = ui.keyRepeated(k)
      case Act.Text(x) => val _ = ui.textInput(x)
      case Act.Gone => ui.pointerGone()
      case _ => ()
    }
    val screen = context.global[ScreenSize].size
    ui.update(dt, screen.x / s, screen.y / s)
  }
  private def backdrop(p: Painter2D): Unit = {
    val s = p.screenSize
    val k = scala.math.max(s.x / 1280f, s.y / 720f) * 1.04f
    val sway = scala.math.sin(time * 0.15).toFloat * 10f
    p.sprite(art("titleart"), s.x / 2f + sway, s.y / 2f, 1280f * k, 720f * k)
    p.additive {
      val f = 1f + 0.08f * scala.math.sin(time * 5.0).toFloat + 0.05f * scala.math.sin(time * 11.0).toFloat
      p.sprite(art("soft"), s.x / 2f + sway - 248f * k, s.y / 2f + 152f * k, 460f * k * f, 460f * k * f, 0f,
          Color.hex(0xffa040, 0.35f))
      for(i <- 0 until 40) {
        val u = (time * (0.03f + (i % 7) * 0.006f) + i * 0.137f) % 1f
        val x = s.x * ((i * 0.6180f) % 1f) + scala.math.sin(time + i).toFloat * 18f
        p.sprite(art("spark"), x, s.y * (1f - u), 8f, 8f, 0f, Color.hex(0xffb860, 0.7f * scala.math.sin(u * 3.14).toFloat))
      }
    }
  }

  private def go(p: String): Unit = { page = p; failure = ""; ui.clearFocus(); ui.changed() }
  private def play(make: Art => (Session, Int)): Unit = context.runtime.loadScene(new PlayScene(make))
  private def open(name: String): Unit = new Shelf(services).read(name).flatMap(SavedGame.read) match {
    case Some(g) =>
      try { val s = Session.load(art.rules, g.state); play(_ => (s, g.guide)) }
      catch { case e: Codec.Unreadable => failure = e.getMessage }
    case None => failure = "That game cannot be read."
  }

  private def root: Widget = page match {
    case "new" => framed("New game", setup, 860f, 640f)
    case "load" => framed("Saved games", loading, 620f, 520f)
    case "options" => framed("Options", OptionsView(settings, services, () => ui.changed()), 560f, 460f)
    case "help" => framed("Help", help.body, 960f, 640f)
    case _ => main
  }
  private lazy val help = new HelpScreen(() => art.rules, () => ui.changed())
  private def framed(title: String, body: Widget, w: Float, h: Float): Widget =
    Window.of(title, body, w, h, 0.5f, Seq(Button("Back")(go("main"))))
  private def wide(text: String, first: Boolean = false)(action: => Unit): Widget =
    Button.of(Label.rich(text).textSize(19f).bold.justify(0.5f).width(230f), on = first, pad = 11f)(action)

  private def main: Widget = {
    val saves = new Shelf(services).names
    val buttons =
      (if(saves.nonEmpty) Seq(wide("Continue", first = true)(open(saves.head)).tooltip(saves.head)) else Nil) ++
        Seq(wide("New game", first = saves.isEmpty)(go("new"))) ++
        (if(saves.nonEmpty) Seq(wide("Load")(go("load"))) else Nil) ++
        Seq(wide("Options")(go("options")), wide("Help")(go("help")), wide("Quit")(services.exit()))
    Stack(
      Anchor(Column.of(Seq(Label.title("Kindlemark", 76f).color(Ink.argb(0xffffd98a)),
          Label.rich("A game of light and dark").textSize(20f).color(Ink.argb(0xffd8c8a8))),
        gap = 0f, cross = Some(0.5f)), 0.2f, 0.08f, 30f),
      Anchor(Column.of(buttons, gap = 7f), 0.86f, 0.6f, 30f),
      if(failure.nonEmpty) Anchor(Box(Label.rich(failure), t.panel), 0.5f, 1f, 20f) else Gap(0f)
    )
  }
  private def loading: Widget = {
    val shelf = new Shelf(services)
    val rows = shelf.names.map { n =>
      Row.of(Seq(Button.of(Label(n).bold.grow(), pad = 9f)(open(n)).grow(),
        Button.icon("disband", 20f)(shelf.drop(n)).tooltip("Deletes it")))
    }
    Column.of((if(failure.nonEmpty) Seq(Label.rich(s"{-$failure}")) else Nil) :+ Scroll("loads")(Column.of(rows,
        gap = 6f)).grow())
  }

  private def setup: Widget = {
    val nations = art.rules.nations
    def choice(title: String, options: Vector[String], at: Int)(f: Int => Unit): Widget = Column.of(Seq(
      Label.rich(title).textSize(15f).bold.color(t.accent),
      Row.of(options.zipWithIndex.map { case (o, i) => Button(o, on = i == at)(f(i)) }, gap = 5f)), gap = 4f)
    val faces = nations.indices.map { i =>
      Button.of(Portrait(i, 74f)(time), on = i == nation, pad = 4f) { nation = i }.tooltip(nations(i).name)
    }
    val n = nations(nation)
    Column.of(Seq(
      Row.of(Seq(
        Portrait(nation, 200f, 20)(time),
        Column.of(Seq(Label.title(n.leader, 25f).color(Ink.rgb(n.color).mix(Ink.White, 0.3f)), Label.rich(n.name).textSize(17f),
          Label.rich("{~Nations differ in their looks and names only.}").textSize(13f), Wrap(faces,
              6f)), gap = 7f).grow()), gap = 18f, cross = Some(0f)),
      Row.of(Seq(
        choice("World", TitleScene.sizes.map(_._1), size) { i => size = i; rivals = scala.math.min(rivals,
            TitleScene.sizes(i)._4) },
        choice("Others", (1 to TitleScene.sizes(size)._4).map(_.toString).toVector, rivals - 1)(i => rivals = i + 1),
        choice("They are", TitleScene.levels.map(_._1), rivalLevel)(rivalLevel = _)), gap = 30f, cross = Some(0f)),
      Check("Show me how to play", settings.guide) { x => settings.guide = x; settings.save() },
      Row.of(Seq(Gap.grow, wide("Begin", first = true)(begin())))
    ) ++ (if(failure.nonEmpty) Seq(Label.rich(s"{-$failure}")) else Nil), gap = 16f)
  }
  private def begin(): Unit = {
    val (_, w, h, _) = TitleScene.sizes(size)
    val options = Options(seed, w, h, rivals, nation = nation, rivalPercent = TitleScene.levels(rivalLevel)._2)
    try { val s = Session.start(art.rules, options); play(_ => (s, 0)) }
    catch { case e: IllegalArgumentException => failure = e.getMessage; seed += 1 }
  }
}
object TitleScene {
  /** Names, widths, heights, and how many others there can be. */
  private val sizes = Vector(("Small", 32, 20, 2), ("Medium", 44, 26, 4), ("Large", 60, 36, 6))
  /** Names, and what others make of what they could. */
  private val levels = Vector(("Gentle", 60), ("Equal", 100), ("Harsh", 130))
}
