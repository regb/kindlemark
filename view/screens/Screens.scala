package kindlemark
package core

import sgl.ui._

/** All layers of the interface of a game, from the bottom up. */
final class Screens(play: Play) {
  private val hud = new Hud(play)
  private val guide = new GuideView(play)
  private val city = new CityScreen(play)
  private val research = new ResearchScreen(play)
  private val nations = new NationsScreen(play)
  private val help = new HelpScreen(() => play.v.rules, () => play.ui.changed())
  private val menus = new MenuScreens(play)
  private val asks = new AskView(play)

  def layers: Seq[Layer] = {
    val asked = play.ask.flatMap(a => asks(a).map(Layer("ask", _, modal = true, level = Level.Popup)))
    val shown = play.screen.flatMap(screen)
    Vector(Layer("hud", hud(shown.isEmpty)), Layer("toast", hud.toast, level = Level.Notice)) ++
      shown.map { root =>
        val last = play.screen.contains(Screen.Ending)
        Layer("screen", root, modal = true, level = Level.Screen,
          shade = !play.screen.exists(_.isInstanceOf[Screen.City]),
          close = if(last) None else Some(() => play.back()), keys = k => !last && play.screenKey(k))
      } ++
      // What to do is seen over what it is to be done in, but not over what has to be answered first.
      (if(asked.isEmpty) guide.layers else Vector.empty) ++ asked
  }
  private def screen(s: Screen): Option[Widget] = s match {
    case Screen.City(id) => play.v.city(id).filter(_.owner == play.v.me).map(city(_))
    case Screen.Research => Some(Window("Science", play, 984f, 720f)(research.body))
    case Screen.Nations => Some(Window("Nations", play)(nations.body))
    case Screen.Help => Some(Window("Help", play)(help.body))
    case Screen.Menu => Some(menus.menu)
    case Screen.Saves => Some(Window("Saved games", play, 620f, 520f)(menus.saves))
    case Screen.Options =>
      Some(Window("Options", play, 560f, 460f)(OptionsView(play.settings, play.services, () => play.redraw())))
    case Screen.Ending => Some(menus.ending)
  }
}

/** The frame that screens have in common. It leaves room for the guide. */
object Window {
  def apply(title: String, play: Play, width: Float = 960f, height: Float = 650f)(body: Widget): Widget = {
    val back = if(play.open.depth > 1) Seq(Button("Back")(play.back())) else Nil
    val side = if(play.guide.lesson.nonEmpty) 1f else 0.5f
    of(title, body, width, height, side, back :+ Button("Close")(play.close()).key("close"))
  }
  def of(title: String, body: Widget, width: Float, height: Float, side: Float, buttons: Seq[Widget]): Widget = {
    val t = Looks.theme
    val head = Row.of(Seq(Label.title(title, 26f).color(t.accent), Gap.grow) ++ buttons)
    Anchor(Box(Column.of(Seq(head, Rule(), body.grow()), gap = 10f), t.panel, 18f).size(width, height), side, 0.5f, 14f)
  }
}
