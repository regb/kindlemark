package kindlemark

import java.nio.file.Path

import _root_.sgl.{DesktopSystemProvider, Input, MemorySaveComponent}
import _root_.sgl.engine.gameobject.{GameContext, Scene, Scope}
import _root_.sgl.headless.opengl.{HeadlessDriver, HeadlessOpenGLApp}
import _root_.sgl.util.NoLoggingProvider

/** The game without a window, driven by hand. */
final class Headless(val width: Int = 1360, val height: Int = 800) {
  private var context: GameContext = null
  private var current: Scene = null
  object app extends HeadlessOpenGLApp with core.AbstractApp with core.GeneratedAssetsProvider
      with DesktopSystemProvider with MemorySaveComponent with NoLoggingProvider {
    override val frameDimension: (Int, Int) = (width, height)
    override protected def firstScene: Scene = new Scene {
      override def load(loaded: GameContext)(using Scope): Unit = {
        context = loaded
        current = new core.TitleScene
        loaded.runtime.loadScene(current)
      }
    }
    override protected def newSeed: Long = 5L
  }
  private val driver = new HeadlessDriver(app)
  export driver.{step, text}
  // The game places things in pixels that are not whole; the pointer is on one.
  def move(x: Float, y: Float): Unit = driver.move(x.toInt, y.toInt)
  def click(x: Float, y: Float, button: Input.MouseButtons.MouseButton = Input.MouseButtons.Left): Unit =
    driver.click(x.toInt, y.toInt, button)
  def play: core.Play = context.world.globals.get[core.Play]
  def art: core.Art = context.world.globals.get[core.Art]
  def playing: Boolean = context.world.globals.getOption[core.Play].nonEmpty
  def services: core.Services = context.world.globals.get[core.Services]
  def settings: core.Settings = context.world.globals.get[core.Settings]

  def load(next: Scene): Unit = { current = next; context.runtime.loadScene(next); step(3) }
  def open(session: game.Session, guide: Int = 99): Unit = load(new core.PlayScene(_ => (session, guide)))
  def start(): Unit = {
    app.start()
    driver.waitUntil("showing the title", timeoutSeconds = 90.0)(context != null)
    step(4)
  }
  def stop(): Unit = app.stop()
  /** Until nobody else acts, and nothing is still to be seen. */
  def settle(): Unit = {
    var n = 0
    step(1)
    while((play.isBusy || play.figures.isBusy) && n < 2000) { step(1, 0.1); n += 1 }
    step(4, 0.15)
  }

  def key(k: Input.Keys.Key): Unit = driver.press(k)
  private def middle(b: _root_.sgl.ui.Bounds, scale: Float): (Float, Float) = (b.centerX * scale, b.centerY * scale)
  /** Clicks on a text of the title. */
  def clickTitle(text: String): Unit = current match {
    case t: core.TitleScene =>
      val (x, y) = t.find(text).getOrElse(throw new NoSuchElementException(s"'$text' is not shown"))
      click(x, y)
    case _ => throw new IllegalStateException("Not in the title")
  }
  /** Clicks on a part of the interface of a game, by its key. */
  def clickKey(key: String): Unit = {
    val (x, y) = at(key)
    click(x, y)
  }
  def at(key: String): (Float, Float) = middle(
    play.ui.boundsOfKey(key).getOrElse(throw new NoSuchElementException(s"There is no $key")), play.scale)
  def clickText(text: String): Unit = {
    val b = play.ui.boundsOfText(text).getOrElse(throw new NoSuchElementException(s"'$text' is not shown"))
    val (x, y) = middle(b, play.scale)
    click(x, y)
  }
  /** Where a tile is on the screen. */
  def place(t: game.Tile): (Float, Float) =
    (play.eye.toScreenX(play.eye.nearX(t)), play.eye.toScreenY(core.Geo.y(play.g, t)))
  def clickTile(t: game.Tile, button: Input.MouseButtons.MouseButton = Input.MouseButtons.Left): Unit = {
    val (x, y) = place(t)
    click(x, y, button)
  }
  /** Where the guide points. */
  def clickSpot(at: core.Pointer, button: Input.MouseButtons.MouseButton): Unit = {
    val (wx, wy) = play.spot(at).getOrElse(throw new NoSuchElementException(s"There is no $at"))
    val (x, y) = (play.eye.toScreenX(wx), play.eye.toScreenY(wy))
    if(x < 0f || x > width || y < 0f || y > height) throw new IllegalStateException(s"$at is out of sight")
    click(x, y, button)
  }
  def save(directory: Path, name: String): Unit = { val _ = driver.savePng(directory.resolve(name + ".png")) }
}
