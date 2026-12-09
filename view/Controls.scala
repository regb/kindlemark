package kindlemark
package core

import scala.collection.mutable

import sgl.{Input, InputActions, InputProcessor}
import sgl.Input.{Keys, MouseButtons}

/** What a player did, whatever they did it with. */
enum Act {
  case Press(x: Float, y: Float, button: Int)
  case Move(x: Float, y: Float)
  case Release(x: Float, y: Float, button: Int)
  case Wheel(notches: Float, x: Float, y: Float)
  case Pinch(factor: Float, x: Float, y: Float)
  case Key(key: Keys.Key)
  case Repeat(key: Keys.Key)
  case Text(text: String)
  case Gone
}

/** Collects input between frames. */
final class Controls extends InputProcessor {
  private val queue = mutable.ArrayBuffer.empty[Act]
  var x = -1f
  var y = -1f
  var touch = false
  private val held = mutable.HashSet.empty[Keys.Key]
  private val fingers = mutable.LinkedHashMap.empty[Int, (Float, Float)]
  private var pinching = false

  def isHeld(key: Keys.Key): Boolean = held(key)
  def shift: Boolean = held(Keys.LeftShift) || held(Keys.RightShift)
  def take(): Vector[Act] = { val all = queue.toVector; queue.clear(); all }

  private def at(px: Int, py: Int): Unit = { x = px.toFloat; y = py.toFloat }
  private def button(b: MouseButtons.MouseButton): Int = b match { case MouseButtons.Left => 0; case MouseButtons.Right => 1; case _ => 2 }

  override def keyDown(key: Keys.Key): Boolean = { held += key; queue += Act.Key(key); true }
  override def keyUp(key: Keys.Key): Boolean = { held -= key; true }
  override def keyRepeated(key: Keys.Key): Boolean = { queue += Act.Repeat(key); true }
  override def textInput(text: String): Boolean = { queue += Act.Text(text); true }
  override def mouseMoved(px: Int, py: Int): Boolean = { touch = false; at(px, py); queue += Act.Move(x, y); true }
  override def mouseDown(px: Int, py: Int, b: MouseButtons.MouseButton): Boolean = { touch = false; at(px,
      py); queue += Act.Press(x, y, button(b)); true }
  override def mouseUp(px: Int, py: Int, b: MouseButtons.MouseButton): Boolean = { at(px,
      py); queue += Act.Release(x, y, button(b)); true }
  override def mouseScrolled(amountX: Float, amountY: Float, unit: Input.ScrollUnits.ScrollUnit): Boolean = {
    // In notches of a wheel.
    val notches = unit match {
      case Input.ScrollUnits.Notches | Input.ScrollUnits.Pages => amountY
      case Input.ScrollUnits.Pixels => amountY / 100f
      case Input.ScrollUnits.Lines => amountY / 3f
    }
    queue += Act.Wheel(notches, x, y)
    true
  }
  override def systemAction(action: InputActions.Action): Boolean = { queue += Act.Key(Keys.Escape); true }

  override def touchDown(px: Int, py: Int, pointer: Int): Boolean = {
    touch = true
    fingers(pointer) = (px.toFloat, py.toFloat)
    if(fingers.size == 1) { at(px, py); queue += Act.Press(x, y, 0) }
    else if(!pinching) { pinching = true; queue += Act.Gone }
    true
  }
  override def touchMoved(px: Int, py: Int, pointer: Int): Boolean = {
    if(pinching && fingers.size >= 2) {
      def spread(): (Float, Float, Float) = {
        val two = fingers.values.take(2).toVector
        val (dx, dy) = (two(0)._1 - two(1)._1, two(0)._2 - two(1)._2)
        (scala.math.max(1f, scala.math.sqrt((dx * dx + dy * dy).toDouble).toFloat), (two(0)._1 + two(1)._1) / 2f,
            (two(0)._2 + two(1)._2) / 2f)
      }
      val before = spread()
      fingers(pointer) = (px.toFloat, py.toFloat)
      val after = spread()
      queue += Act.Pinch(after._1 / before._1, after._2, after._3)
    } else {
      fingers(pointer) = (px.toFloat, py.toFloat)
      at(px, py)
      queue += Act.Move(x, y)
    }
    true
  }
  override def touchUp(px: Int, py: Int, pointer: Int): Boolean = {
    fingers.remove(pointer)
    if(!pinching) { at(px, py); queue += Act.Release(x, y, 0); queue += Act.Gone }
    if(fingers.isEmpty) pinching = false
    true
  }
}
