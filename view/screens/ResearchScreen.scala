package kindlemark
package core

import kindlemark.game._
import sgl.ui._

/** All there is to know, from the left to the right. */
final class ResearchScreen(play: Play) {
  private val t = Looks.theme
  private def v: PlayerView = play.v
  private val (w, h, gapX, gapY) = (138f, 92f, 24f, 8f)

  /** Each tech stands right of all it needs. */
  private lazy val columns: Map[String, Int] = v.rules.techs.foldLeft(Map.empty[String, Int]) { (d, x) =>
    d + (x.id -> x.after.map(d(_) + 1).maxOption.getOrElse(0))
  }
  private def left(id: String): Float = columns(id) * (w + gapX)
  private def top(id: String): Float = v.rules.tech(id).row * (h + gapY) / 2f

  def body: Widget = {
    val techs = v.rules.techs
    val width = techs.map(x => left(x.id)).max + w
    val height = techs.map(x => top(x.id)).max + h
    val known = v.player.techs
    // What leads to what, under the techs.
    val links = Drawing(width, height) { (s, b) =>
      for(x <- techs; a <- x.after) {
        val c = Ink.argb(if(known(a)) 0xffb89a5a else 0xff4a5664)
        val (x0, y0) = (b.x + left(a) + w, b.y + top(a) + h / 2f)
        val (x1, y1) = (b.x + left(x.id), b.y + top(x.id) + h / 2f)
        s.line(x0, y0, x1, y1, 2.5f, c)
      }
    }
    val tree = Stack(links, Absolute(width, height, techs.map(x => (left(x.id), top(x.id), node(x)))))
    val now = v.player.researching.map(v.rules.tech) match {
      case Some(x) => s"We study {*${x.name}}: ${v.player.science} of ${x.cost} [lore], ${v.sciencePerTurn} more each turn."
      case None => s"We study nothing. Our cities make ${v.sciencePerTurn} [lore] each turn."
    }
    Column.of(Seq(Label.rich(now), Scroll.both("techs")(tree).grow()), gap = 10f)
  }
  private def node(x: Tech): Widget = {
    val known = v.player.techs(x.id)
    val current = v.player.researching.contains(x.id)
    val refusal = v.refusal(Command.Research(x.id))
    val unlocks = Describe.unlocks(v.rules, x.id)
    val cost =
      if(known) ""
      else Describe.turnsFor(x.cost - v.player.science,
          v.sciencePerTurn).fold(s"{~${x.cost} [lore]}")(n => s"{~[hour]$n}")
    val content = Column.of(Seq(
      Row(Label.rich(x.name).textSize(15.5f).bold.color(if(known) t.good else if(refusal.isEmpty || current) t.text else t.dim).grow(),
          Label.rich(cost).textSize(13f)),
      Label.rich(unlocks.map { case (icon, name, _) => s"[$icon] $name" }.mkString("\n")).textSize(12.5f)
    ), gap = 1f)
    val tip = s"{*${x.name}}" + unlocks.map { case (icon, name,
        what) => s"\n[$icon] $name: {~${what.replace("\n", ", ")}}" }.mkString +
      (if(known || current) "" else refusal.fold("")(r => s"\n{-${r.reason}}"))
    Button.of(content.grow(), enabled = refusal.isEmpty || known, on = current, pad = 8f) {
      if(!known && !current) {
        play.order(Command.Research(x.id))
        play.services.play("lore", 0.4f)
      }
    }.key(s"tech:${x.id}").size(w, h).tooltipRich(tip)
  }
}
