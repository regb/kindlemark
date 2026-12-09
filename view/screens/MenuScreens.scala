package kindlemark
package core

import kindlemark.game.{Grid as _, *}
import sgl.ui._

/** What is not about the game itself, and how it ends. */
final class MenuScreens(play: Play) {
  private val t = Looks.theme
  private def v: PlayerView = play.v
  private var name = ""
  private def wide(text: String)(action: => Unit): Widget =
    Button.of(Label.rich(text).textSize(17f).bold.justify(0.5f).width(210f), pad = 10f)(action)

  def menu: Widget = Anchor(Box(Column.of(Seq(
    Label.title("Menu", 28f).color(t.accent).justify(0.5f), Gap(2f),
    wide("Back to the game")(play.close()),
    wide("Save")(play.enter(Screen.Saves)),
    wide("Options")(play.enter(Screen.Options)),
    wide("Help")(play.enter(Screen.Help)),
    wide("Leave the game") {
      if(!play.isBusy) { val _ = play.save("Autosave") }
      play.leave()
    },
    Label.rich("{~It is saved when you leave.}").textSize(13f).justify(0.5f)
  ), gap = 8f), t.panel, 24f))

  def saves: Widget = {
    val shelf = new Shelf(play.services)
    if(name.isEmpty) name = s"${v.nation(v.me).fold("")(_.name.stripPrefix("The "))}, turn ${v.turn}"
    def save(): Unit = if(name.trim.nonEmpty && play.save(name.trim)) { name = ""; play.close(); play.say("Saved") }
    val list = shelf.names.map { n =>
      Row.of(Seq(Label.rich(n).grow(), Button("Save over it") { name = n; save() },
          Button.icon("disband", 18f)(shelf.drop(n)).tooltip("Deletes it")))
    }
    Column.of(Seq(Row(TextField("savename", name, "Name", 40, onEnter = Some(() => save()))(name = _).grow(),
        Button("Save")(save())),
      Rule(), Scroll("saves")(Column.of(list, gap = 5f)).grow()), gap = 10f)
  }

  def ending: Widget = {
    val won = v.ending.exists(_.winner == v.me)
    val title = if(won) "You have won!" else if(!v.player.alive) "Your nation is no more" else "You have lost"
    val how = v.ending match {
      case Some(e) if won => s"Your nation has won ${Describe.victory(e.by)}, on turn ${v.turn}."
      case Some(e) => s"${Banner.name(v, e.winner)} have won ${Describe.victory(e.by)}, on turn ${v.turn}."
      case None => "Your last city has fallen."
    }
    val ranks = v.everyone.sortBy(o => -v.score(o)).map { o =>
      Row(Picture("banner", 18f, Ink.rgb(Banner.rgb(v, o))),
        Label.rich(v.nation(o).fold("")(_.name) + (if(o == v.me) "  {*you}" else "")).bold.grow(), Label.rich(v.score(o).toString).textSize(17f).bold.color(t.accent))
    }
    Anchor(Box(Column.of(Seq(
      Row.of(Seq(Picture(if(won) "marvel" else "fallen", 56f)), justify = 0.5f),
      Label.title(title, 36f).color(if(won) t.accent else t.bad).justify(0.5f), Label.rich(how).textSize(17f).justify(0.5f), Rule()) ++
          ranks ++
      Seq(Rule(), Row.of(Seq(Button("Look around")(play.close()), Button("Leave the game")(play.leave())),
          justify = 0.5f)), gap = 10f), t.panel, 28f)
      .width(520f))
  }
}

/** Choices that outlive a game. */
object OptionsView {
  def apply(s: Settings, services: Services, changed: () => Unit): Widget = {
    def set(f: => Unit): Unit = { f; s.save(); changed() }
    def percent(f: Float): String = s"${scala.math.round(f * 100)}%"
    val sliders = Grid(3, Seq(
      Label.rich("Sound"), Slider(s.sound, 0f, 1f, 0.05f)(x => set(s.sound = x)), Label.rich(percent(s.sound)),
      Label.rich("Music"), Slider(s.music, 0f, 1f, 0.05f)(x => set(s.music = x)), Label.rich(percent(s.music)),
      Label.rich("Size of the interface"), Slider(s.scale, 0.8f, 1.6f, 0.1f)(x => set(s.scale = x)), Label.rich(percent(s.scale))
    ), 16f, 12f)
    Column.of(Seq(
      sliders,
      Rule(),
      Check("Show the guide", s.guide)(x => set(s.guide = x)),
      Check("Show what each tile gives", s.yields)(x => set(s.yields = x)),
      Check("Show the sides of tiles", s.grid)(x => set(s.grid = x)),
      Check("Quick moves and fights", s.quick)(x => set(s.quick = x))
    ) ++ (if(services.silent) Seq(Label.rich("{-There is no sound: no audio device could be opened.}")) else Nil), gap = 12f, cross = Some(0f))
  }
}

/** What has to be answered before anything else. */
final class AskView(play: Play) {
  private val t = Looks.theme
  private def v: PlayerView = play.v

  def apply(a: Ask): Option[Widget] = a match {
    case Ask.Offered(o) =>
      def reply(yes: Boolean): Unit = { play.answered(a); play.order(Command.Reply(o.from, o.treaty, yes)) }
      val (text, good) = o.treaty match {
        case Treaty.Trade => ("\"Let our carts go between our cities.\"", "Both get 1 [trade] gold more in every city.")
        case Treaty.Peace => ("\"Enough blood. Let there be light for both of us.\"",
            "The war ends, and nobody can begin another for 10 turns.")
      }
      nation(o.from).map(_(text, good, Seq(Button(if(o.treaty == Treaty.Trade) "Trade" else "Make peace")(reply(true)).key("yes"), Button("No")(reply(false)))))
    case Ask.Met(o) =>
      nation(o).map(_("\"So there are other lights out there.\"",
          "We have met a nation. Nations you know are in the Nations screen, where you can trade with them or fight them.",
        Seq(Button("Welcome")(play.answered(a)).key("yes"),
            Button("Go to Nations") { play.answered(a); play.show(Screen.Nations) })))
    case Ask.AtWar(o) =>
      nation(o).map(_("\"Your lamps will be ours.\"",
          "{-They have declared war on us.} They can attack now, and so can we.", Seq(Button("So be it")(play.answered(a)).key("yes"))))
    case Ask.Sure(question, yes, c) =>
      Some(Anchor(Box(Column.of(Seq(Label.rich(question).textSize(18f).bold.justify(0.5f),
        Row.of(Seq(Button(yes) { play.answered(a); play.order(c) }.key("yes"), Button("No")(play.answered(a))),
            justify = 0.5f)), gap = 16f), t.panel, 24f)))
  }
  private def nation(o: PlayerId): Option[(String, String,
      Seq[Widget]) => Widget] = for(n <- v.nation(o); i <- v.nationIndex(o)) yield
    (said: String, means: String, buttons: Seq[Widget]) => {
      val regard = if(v.atWar(o)) -40.0 else 10.0
      Anchor(Box(Row.of(Seq(
        Portrait(i, 200f, regard)(play.time),
        Column.of(Seq(Label.title(n.leader, 24f).color(Ink.rgb(n.color).mix(Ink.White, 0.3f)), Label.rich(n.name).textSize(16f),
            Label.rich(said).textSize(17f), Label.rich(means), Gap.grow,
          Row.of(buttons)), gap = 9f).size(340f, 250f)
      ), gap = 20f, cross = Some(0f)), t.panel, 22f))
    }
}
