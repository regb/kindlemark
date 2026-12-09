package kindlemark
package core

import kindlemark.game._
import sgl.ui._

/** Those one has met, and what one can agree on with them. */
final class NationsScreen(play: Play) {
  private val t = Looks.theme
  private def v: PlayerView = play.v
  private var chosen: Option[PlayerId] = None

  def body: Widget = {
    val met = v.met
    if(met.isEmpty) Anchor(Column.of(Seq(
      Label.rich("We have met nobody yet").textSize(19f).bold.justify(0.5f),
      Label.rich("{~Others live out there. Scouts that explore find them.}").justify(0.5f)), cross = Some(0.5f)))
    else {
      val who = chosen.filter(met.contains).getOrElse(met.head)
      val list = (v.me +: met).sortBy(o => -v.score(o)).map(row(_, who))
      Row.of(Seq(
        Scroll("nations")(Column.of(Label.rich("{~By score}").textSize(13f) +: list, gap = 5f)).width(330f),
        Scroll("nation")(detail(who)).grow()), gap = 20f, cross = None)
    }
  }
  private def row(o: PlayerId, who: PlayerId): Widget = {
    val mine = o == v.me
    val state = if(mine) "{*You}" else standing(o)
    val content = Row.of(Seq(emblem(o, 30f), Column.of(Seq(Label.rich(v.nation(o).fold("")(_.name)).textSize(16f).bold,
        Label.rich(state).textSize(13f)), gap = 0f).grow(),
      Label.rich(v.score(o).toString).textSize(17f).bold.color(t.accent).tooltip("Score, for cities, people, buildings, science and land")), gap = 10f)
    Button.of(content.grow(), enabled = !mine, on = o == who, pad = 7f) { chosen = Some(o) }.key(s"nation:${o: Int}")
  }
  def emblem(o: PlayerId, side: Float): Widget = {
    val rgb = Ink.rgb(Banner.rgb(v, o))
    Drawing(side, side) { (s, b) =>
      val (x, y, w, h) = (b.x, b.y, b.width, b.height)
      s.image("disc", x, y, w, h, rgb.mix(Ink.Black, 0.5f))
      s.image(Banner.emblem(v, o), x + w * 0.16f, y + h * 0.16f, w * 0.68f, h * 0.68f, rgb.mix(Ink.White, 0.35f))
    }
  }
  private def standing(o: PlayerId): String = v.relation(o) match {
    case Some(r) if r.war => "{-War}"
    case Some(r) if r.trade => "{+Peace and trade}"
    case Some(r) if v.turn < r.truceUntil => s"Peace, {~a truce until turn ${r.truceUntil}}"
    case _ => "Peace"
  }
  /** How they look at us, for their faces. */
  private def regard(o: PlayerId): Double = v.relation(o).fold(0.0)(r => if(r.war) -40.0 else if(r.trade) 30.0 else 0.0)
  private def said(o: PlayerId): String = v.relation(o) match {
    case Some(r) if r.war => "\"You stand in our light. Not for long.\""
    case Some(r) if r.trade => "\"May your lamps burn long. Ours burn better for your trade.\""
    case Some(r) if v.turn < r.truceUntil => "\"The swords are put away. Let us leave them there.\""
    case _ => "\"It is dark enough without quarrels. What brings you?\""
  }

  private def detail(o: PlayerId): Widget = {
    val n = v.nation(o).get
    val trade = Command.Propose(o, Treaty.Trade)
    val peace = Command.Propose(o, Treaty.Peace)
    val war = Command.DeclareWar(o)
    def button(text: String, c: Command, tip: String)(action: => Unit): Widget = {
      val refusal = v.refusal(c)
      Button(text, enabled = refusal.isEmpty)(action).tooltipRich(tip + refusal.fold("")(r => s"\n{-${r.reason}}")).width(230f)
    }
    val others = v.met.filter(x => x != o && v.relationOf(o, x).nonEmpty).map { x =>
      val r = v.relationOf(o, x).get
      s"${if(r.war) "{-They are at war with" else if(r.trade) "{+They trade with" else "{~They are at peace with"} ${v.nation(x).fold("")(_.name)}}"
    }
    val known = v.citiesKnown.filter(_.owner == o)
    val buttons = if(v.atWar(o)) Seq(button("Offer peace", peace, "They answer on their turn.")(play.order(peace)))
      else Seq(
        button("Offer to trade", trade, "Both of you get 1 [trade] gold more in every city. They answer on their turn.")(play.order(trade)),
        button("Declare war", war, "Only those at war can fight each other, and take cities.")(
          play.sure(s"Declare war on ${n.name}?", "Declare war", war)))
    Column.of(Seq(
      Row.of(Seq(
        Portrait(v.nationIndex(o).get, 232f, regard(o))(play.time),
        Column.of(Seq(Label.title(n.leader, 25f).color(Ink.rgb(n.color).mix(Ink.White, 0.3f)),
            Label.rich(n.name).textSize(17f),
          Label.rich(standing(o)), Label.rich(s"{~${said(o)}}"), Gap(4f)) ++ buttons, gap = 8f).grow()), gap = 18f, cross = Some(0f)),
      Label.rich(if(known.isEmpty) "{~We know none of their cities.}" else
        s"Cities we know: ${known.map(c => s"${RichText.escape(c.name)} (${c.population})").mkString(", ")}")
    ) ++ others.map(Label.rich(_)), gap = 12f)
  }
}
