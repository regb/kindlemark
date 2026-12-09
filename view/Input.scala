package kindlemark
package core

import sgl.Input.Keys
import sgl.engine.gameobject._

/** Follows input, and the time: first to the interface, and what it does not
  * want to the land.
  */
object PlaySystem extends GameSystem {
  override val id: SystemId = SystemId("kindlemark.play")

  private var pressed = false
  private var dragging = false
  private var pressX = 0f
  private var pressY = 0f

  override def run(context: GameContext)(using Scope): Unit = {
    val play = context.global[Play]
    val s = play.scale
    play.surface.scale = s
    play.services.updateAudio(context.dt, play.settings)
    play.controls.take().foreach {
      case Act.Press(x, y, b) => press(play, x, y, b, s)
      case Act.Move(x, y) => move(play, x, y, s)
      case Act.Release(x, y, b) => release(play, x, y, b, s)
      case Act.Wheel(n, x, y) =>
        if(!play.ui.wheel(n, x / s, y / s)) play.eye.zoomBy(scala.math.pow(1.16, -n.toDouble).toFloat, x, y)
      case Act.Pinch(f, x, y) => if(!play.ui.blocked) play.eye.zoomBy(f, x, y)
      case Act.Key(k) =>
        if(!play.ui.keyDown(k, play.controls.shift)) key(play, k)
      case Act.Repeat(k) => val _ = play.ui.keyRepeated(k)
      case Act.Text(t) => val _ = play.ui.textInput(t)
      case Act.Gone =>
        play.ui.pointerGone()
        pressed = false
        dragging = false
    }
    pan(play, context.dt)
    play.update(context.dt)
    play.ui.update(context.dt, play.screenSize.x / s, play.screenSize.y / s)
  }

  private def pan(play: Play, dt: Float): Unit = if(!play.ui.isEditing && !play.ui.blocked) {
    val c = play.controls
    def axis(less: Keys.Key, more: Keys.Key): Float = (if(c.isHeld(more)) 1f else 0f) - (if(c.isHeld(less)) 1f else 0f)
    val (dx, dy) = (axis(Keys.Left, Keys.Right), axis(Keys.Up, Keys.Down))
    if(dx != 0f || dy != 0f) play.eye.pan(dx * 900f * dt, dy * 900f * dt)
  }
  private def tileAt(play: Play, x: Float, y: Float) =
    Geo.tile(play.g, play.eye.worldX(x), play.eye.worldY(y)).filter(_ => !play.ui.blocked)

  private def press(play: Play, x: Float, y: Float, b: Int, s: Float): Unit = {
    val used = if(b == 0) play.ui.pointerDown(x / s, y / s) else b == 1 && play.ui.pointerSecondary(x / s, y / s)
    if(!used) b match {
      case 0 =>
        pressed = true
        dragging = false
        pressX = x
        pressY = y
      case 1 => tileAt(play, x, y).foreach(play.act)
      case _ => ()
    }
  }
  private def move(play: Play, x: Float, y: Float, s: Float): Unit = {
    val caught = play.ui.pointerMoved(x / s, y / s)
    if(pressed) {
      val (dx, dy) = (x - pressX, y - pressY)
      if(!dragging && dx * dx + dy * dy > 64f) dragging = true
      if(dragging) {
        play.eye.drag(dx, dy)
        pressX = x
        pressY = y
      }
    }
    play.hover = if(caught) None else tileAt(play, x, y)
  }
  private def release(play: Play, x: Float, y: Float, b: Int, s: Float): Unit = if(b == 0) {
    val used = play.ui.pointerUp(x / s, y / s)
    if(pressed && !used && !dragging) if(!play.ui.blocked) play.click(play.eye.worldX(x), play.eye.worldY(y))
    pressed = false
    dragging = false
  }

  /** What no layer of the interface has used. */
  private def key(play: Play, k: Keys.Key): Unit = if(!play.ui.blocked) k match {
    case Keys.Escape =>
      if(play.aiming) { play.aiming = false; play.ui.changed() }
      else if(play.troop.nonEmpty) play.select(None)
      else play.show(Screen.Menu)
    case Keys.Enter => play.proceed()
    case Keys.Tab => play.next()
    case Keys.Z => play.undo()
    case Keys.G => if(play.mine.nonEmpty) { play.aiming = !play.aiming; play.ui.changed() }
    case Keys.Home | Keys.C => play.v.myCities.headOption.foreach(c => play.eye.lookAt(c.tile))
    case Keys.Y =>
      play.settings.yields = !play.settings.yields
      play.redraw()
    case _ if play.screenKey(k) => ()
    case _ =>
      val name = k match { case Keys.Space => "Space"; case other => other.toString.stripPrefix("Num") }
      for(t <- play.mine; a <- Actions.of(play.v, t).find(_.key == name)) play.order(a.command)
  }
}
