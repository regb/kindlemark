package kindlemark
package core

import kindlemark.game.{Grid as _, *}
import sgl.ui._

/** How to play, and all the rules, as they are in the data. */
final class HelpScreen(rules: () => Rules, changed: () => Unit) {
  private val t = Looks.theme
  private var page = "Basics"
  private def r: Rules = rules()

  private val text: Map[String, String] = Map(
    "Basics" ->
      """{*What you do}
        |You lead a nation in a world without a sun. Found cities, use the land around them, learn, and deal with
        |your neighbors, or fight them.
        |
        |{*A turn}
        |The big button at the bottom right always shows what is left to do: something to study, a city that makes
        |nothing, someone who waits for orders. When nothing is left, it ends the turn.
        |
        |{*Getting around}
        |Click someone to choose them, then click an outlined tile to go there, or a red one to attack.
        |The right button sends them anywhere, for as many turns as it takes. Drag the land to look around,
        |and turn the wheel to come closer. Click a city to open it.
        |
        |{*What the land gives}
        |[bread] food makes cities grow. [craft] production makes things. [lore] science brings new ones.
        |[trade] gold pays for buildings and soldiers, and can finish at once what a city makes.""",
    "Light" ->
      """{*Light is land}
        |Only lit land can be used. A city lights the land within two tiles, which is yours. It shines further once six
        |people live there, and with a {*lamp house} and a {*great lamp}.
        |
        |{*Lamp posts}
        |Workers make them on your land, or right beside it. They light everything within two tiles, night and day,
        |and so make your land larger.
        |
        |{*Night}
        |After ten days there are four nights. The light of cities reaches one tile less far, so that some land cannot
        |be worked, and nobody sees further than one tile into the dark.
        |
        |{*What lives in the dark}
        |Creatures come at night from where there is no light, stronger ones every night. They fight worse in the light,
        |and by day it burns them away. Your soldiers fight worse in the dark. Keep soldiers on guard in every city.""",
    "Fighting" ->
      """{*Attacking}
        |Choose a soldier: whoever they can attack is marked red. Point at them to see how it would go.
        |Each soldier attacks once a turn. Archers, gunners and boats strike from two tiles away, and nothing strikes
        |back.
        |
        |{*What counts}
        |Strength and health first. Forests and hills shelter those who are attacked, and being on guard makes them up
        |to 30% harder to beat. In the dark soldiers are 25% weaker.
        |
        |{*Healing}
        |Those who neither move nor fight heal 10% a turn in the light, and 20% in one of your cities.
        |
        |{*Taking a city}
        |Bring down its health, beat those in it, and go in with someone who fights hand to hand. Walls help a lot.
        |It takes several soldiers.""",
    "Winning" ->
      """{*The Great Lantern}
        |Build its frame, its lens and its flame, one after the other, in any of your cities. With the flame, you win.
        |You need Masonry, Optics and Sunstone for them. Others try the same, and you are told when they get closer.
        |
        |{*Conquest}
        |Be the last nation that has a city.
        |
        |{*Score}
        |When the last turn is over, the highest score wins. Cities, people, buildings, science and land all count.""",
    "Keys" ->
      """{*Enter}   what is left to do, or the end of the turn
        |{*Tab}   the next one who waits for orders
        |{*Z}   take back what was done, as long as it has shown nothing new
        |{*Esc}   let go of what is chosen, or leave a screen
        |{*Arrows}   look around        {*C}   look at the capital
        |{*R}   science     {*N}   nations     {*H}   help     {*M}   menu
        |{*Y}   what each tile gives
        |
        |For the one who is chosen:
        |{*B}   found a city      {*1} to {*6}   improve the land
        |{*A}   work or explore alone      {*F}   guard, or sleep
        |{*G}   go somewhere      {*Space}   skip the turn      {*X}   wake up"""
  ).map { case (k, s) => k -> flow(s.stripMargin) }

  /** Lines of a paragraph are one, and headings stay on their own. */
  private def flow(s: String): String = s.split("\n\n").map { part =>
    val lines = part.split("\n").toVector
    val (head, rest) = lines.span(l => l.startsWith("{*") && l.endsWith("}"))
    if(rest.exists(_.startsWith("{*"))) part else (head :+ rest.mkString(" ")).mkString("\n")
  }.mkString("\n\n")

  private val pages = Vector("Basics", "Light", "Fighting", "Winning", "Keys", "Land", "Soldiers", "Buildings")

  def body: Widget = Row.of(Seq(
    Column.of(pages.map(p => Button(p, on = p == page) { page = p; changed() }.key(s"help:$p")), gap = 6f).width(140f),
    Scroll(s"help$page")(content).grow()
  ), gap = 18f, cross = None)

  private def content: Widget = page match {
    case "Land" =>
      table("Ground", r.terrains.map(x => (x.name,
          if(x.blocked) "Nobody can cross it" else Describe.yields(x.yields) + (if(x.rough) "   {~slow to cross}" else "")))) ++
        table("What grows on it", r.covers.map(x => (x.name, gains(x.yields) +
          (if(x.rough) "   {~slow to cross}" else "") + (if(x.shelter > 0) s"   {~+${x.shelter}% defense}" else "")))) ++
        table("What is found there", r.resources.map(x => (s"[f_${x.id}] ${x.name}", gains(x.yields)))) ++
        table("What workers make", r.improvements.map(x => (x.name,
            Describe.improvement(x).replace("\n", ",  ") + needs(x.tech)))) |> column
    case "Soldiers" => table("", r.troops.filterNot(_.dark).map(k => (k.name, facts(k) + needs(k.tech)))) ++
      table("In the dark", r.troops.filter(_.dark).map(k => (k.name, facts(k)))) |> column
    case "Buildings" => table("", r.buildings.map(b => (b.name,
        Describe.product(r, b).replace("\n", ",  ") + s"   {~${b.cost} [craft]}" + needs(b.tech)))) |> column
    case p => column(Vector(Label.rich(text(p)).textSize(16f)))
  }
  extension(rows: Vector[Widget]) private def |>(f: Vector[Widget] => Widget): Widget = f(rows)
  private def column(all: Vector[Widget]): Widget = Column.of(all, gap = 6f)
  private def gains(y: Yields): String =
    Describe.parts(y).collect { case (icon, n) if n != 0 => s"${Describe.signed(n)} [$icon]" }.mkString("   ")
  private def needs(tech: Option[String]): String = tech.fold("")(x => s"   {~needs ${r.tech(x).name}}")
  private def facts(k: TroopKind): String = Describe.troop(r, k).replace("\n",
      ",  ") + (if(k.cost > 0) s"   {~${k.cost} [craft]}" else "")
  private def table(title: String, rows: Vector[(String, String)]): Vector[Widget] = {
    val cells = rows.flatMap { case (a, b) => Vector(Label.rich(a).bold, Label.rich(b)) }
    (if(title.isEmpty) Vector.empty else Vector(Label.rich(title).textSize(17f).bold.color(t.accent))) :+ Grid(2, cells, 18f, 5f, Set(1))
  }
}
