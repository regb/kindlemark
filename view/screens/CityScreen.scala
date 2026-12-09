package kindlemark
package core

import kindlemark.game._
import sgl.ui._

/** A city: what it gives, what it makes, and what it could make. The land it works is seen beside it. */
final class CityScreen(play: Play) {
  private val t = Looks.theme
  private def v: PlayerView = play.v
  private var naming: Option[String] = None

  def apply(c: City): Widget = {
    val head = Row.of(
      name(c) ++ Seq(Gap.grow, Button("<")(turn(c, -1)).tooltip("Another city"),
          Button(">")(turn(c, 1)).tooltip("Another city"),
        Button("Close")(play.close()).key("close")))
    val body = Row.of(Seq(
      Scroll(s"facts")(facts(c)).width(280f),
      Column.of(Seq(making(c), Rule(), Label.rich("What it could make").textSize(17f).bold.color(t.accent),
          Scroll("products")(products(c)).grow()), gap = 9f).grow()
    ), gap = 18f, cross = None)
    Anchor(Box(Column.of(Seq(head, Rule(), body.grow()), gap = 10f), t.panel, 18f).size(760f, 690f), 1f, 1f, 12f)
  }
  private def turn(c: City, by: Int): Unit = {
    val all = v.myCities
    val i = all.indexWhere(_.id == c.id)
    play.openCity(all((i + by + all.size) % all.size).id)
  }
  private def name(c: City): Seq[Widget] = naming match {
    case Some(text) =>
      def done(): Unit = { play.order(Command.Rename(c.id, naming.getOrElse(text))); naming = None }
      Seq(TextField("cityname", text, "Name", 24, onEnter = Some(() => done()))(x => naming = Some(x)), Button("OK")(done()))
    case None => Seq(
      Picture("holdicon", 28f), Label.title(c.name, 26f).color(t.accent),
      Button.plain(Label.rich("{~rename}").textSize(13f)) { naming = Some(c.name); play.ui.focus("cityname") }
    )
  }

  private def facts(c: City): Widget = {
    val a = v.account(c)
    val growth =
      if(a.surplus > 0) Describe.turnsFor(c.growsAt - c.food, a.surplus).fold("")(n => s"grows in ${Describe.turns(n)}")
      else if(a.surplus == 0) "{~does not grow}"
      else "{-starves}"
    def line(icon: String, what: String, n: Int, tip: String): Widget =
      Row(Picture(icon, 24f), Label.rich(what).grow(), Label.rich(n.toString).textSize(18f).bold).tooltipRich(tip)
    def sources(f: Yields => Int): String = {
      val percent = f(a.percent)
      s"Land gives ${f(a.land)}.\nPeople and buildings give ${f(a.buildings)}." + (if(percent != 0) s"\nBuildings add $percent%." else "")
    }
    val focus = Focus.values.toVector.map { f =>
      val icon = f match {
        case Focus.Balanced => "council"
        case Focus.Food => "bread"
        case Focus.Production => "craft"
        case Focus.Science => "lore"
        case Focus.Gold => "trade"
      }
      val tip = if(f == Focus.Balanced) "A bit of everything" else s"People work where there is most ${f.toString.toLowerCase}"
      Button.icon(icon, 24f, on = c.focus == f)(play.order(Command.SetFocus(c.id, f))).tooltipRich(tip)
    }
    val built = v.rules.buildings.filter(b => c.buildings(b.id)).map { b =>
      Row(Picture(Describe.icon(b), 20f), Label.rich(b.name)).tooltipRich(s"{*${b.name}}\n${Describe.product(v.rules, b)}")
    }
    val here = v.troopsAt(c.tile).map { x =>
      val face = Drawing(40f, 40f)((s, b) => Banner.troop(s, play.art, v.kind(x), Banner.rgb(v, x.owner),
          b.x, b.y, b.width, play.time))
      Button.of(face, pad = 3f) { play.close(); play.select(Some(x.id)) }.tooltipRich(s"{*${v.kind(x).name}}\n${Describe.order(v, x)}")
    }
    Column.of(Seq(
      Row(Picture("people", 28f), Label.rich(s"${Describe.plural(c.population, "citizen")}").textSize(18f).bold.grow()),
      Bar(c.food.toFloat / c.growsAt, Ink.argb(0xff9fbf5a), s"${c.food} / ${c.growsAt} [bread]".replace(" [bread]", " food")),
      Label.rich(growth),
      Rule(),
      line("bread", "Food", a.total.food, s"${sources(_.food)}\nPeople eat ${a.eaten}."),
      line("craft", "Production", a.total.production, sources(_.production)),
      line("lore", "Science", a.total.science, sources(_.science)),
      line("trade", "Gold", a.total.gold, sources(_.gold) + (if(a.trade > 0) s"\nTrade gives ${a.trade}." else "")),
      Label.rich(s"{~Each citizen works one tile and eats 2 food. People are on the ${Describe.plural(a.worked.size, "tile")} with a bright edge.}").textSize(13f),
      Rule(),
      Label.rich("Work for").textSize(15f).bold.color(t.accent), Row.of(focus, gap = 5f),
      Rule(),
      Label.rich("Buildings").textSize(15f).bold.color(t.accent)
    ) ++ (if(built.isEmpty) Seq(Label.rich("{~None yet}")) else built) ++
      (if(here.isEmpty) Nil else Seq(Rule(), Label.rich("Who is there").textSize(15f).bold.color(t.accent),
          Row.of(here, gap = 5f))), gap = 8f)
  }

  private def making(c: City): Widget = c.queue.headOption.flatMap(v.rules.product) match {
    case None => Column.of(Seq(Label.rich("It makes nothing").textSize(18f).bold.color(t.bad), Label.rich("{~Press something below.}")),
        gap = 2f)
    case Some(p) =>
      val per = v.account(c).total.production
      val turns = Describe.turnsFor(p.cost - c.production, per).fold("never, as it makes nothing")(Describe.turns)
      val price = v.rushCost(c).getOrElse(0)
      val refusal = v.refusal(Command.Rush(c.id))
      val rush = Button.rich(s"Finish now: $price [trade]", enabled = refusal.isEmpty)(play.order(Command.Rush(c.id))).key("rush")
        .tooltipRich("Pays gold to have it done at once." + refusal.fold("")(r => s"\n{-${r.reason}}"))
      val rest = c.queue.zipWithIndex.drop(1).map { case (id, i) =>
        val q = v.rules.product(id).get
        Button.plain(Row.of(Seq(Picture(Describe.icon(q), 18f), Label.rich(q.name).textSize(14f), Label.rich("{~x}").textSize(14f)), gap = 5f))(
          play.order(Command.Dequeue(c.id, i))).tooltip("Takes it off the list")
      }
      Column.of(Seq(
        Row(picture(p, 46f), Column.of(Seq(Label.rich(s"Making ${p.name}").textSize(18f).bold,
            Label.rich(s"$turns  {~at $per [craft] each turn}")), gap = 1f).grow(),
          Button.icon("disband", 20f)(play.order(Command.Dequeue(c.id, 0))).tooltip("Makes something else")),
        Bar(scala.math.min(1f, c.production.toFloat / p.cost), Ink.argb(0xffd9a05a),
            s"${scala.math.min(c.production, p.cost)} / ${p.cost}"),
        Row(rush, Gap.grow)
      ) ++ (if(rest.isEmpty) Nil else Seq(Wrap(Label.rich("{~then}").textSize(14f) +: rest, 4f))), gap = 7f)
  }
  private def picture(p: Product, side: Float): Widget = p match {
    case k: TroopKind =>
      val rgb = Banner.rgb(v, v.me)
      Drawing(side, side)((s, b) => Banner.troop(s, play.art, k, rgb, b.x, b.y, b.width, play.time))
    case b: Building => Picture(Describe.icon(b), side)
  }

  private def products(c: City): Widget = {
    val per = v.account(c).total.production
    def rows(all: Vector[Product]): Vector[Widget] = all.map { p =>
      // What was begun is worth something to whatever comes first.
      val kept = if(c.queue.isEmpty) c.production else 0
      val turns = Describe.turnsFor(p.cost - kept, per).fold("")(Describe.turns)
      val what = Describe.product(v.rules, p).replace("\n", ",  ")
      val row = Row.of(Seq(picture(p, 40f), Column.of(Seq(Label.rich(p.name).textSize(16f).bold, Label.rich(s"{~$what}").textSize(13f)),
          gap = 0f).grow(),
        Column.of(Seq(Label.rich(turns).textSize(15f).bold, Label.rich(s"{~${p.cost} [craft]}").textSize(13f)), gap = 0f, cross = Some(1f))), gap = 10f)
      Button.of(row.grow(), pad = 7f)(play.order(Command.Enqueue(c.id, p.id))).key(s"make:${p.id}")
        .tooltipRich(s"{*${p.name}}\n${Describe.product(v.rules, p)}")
    }
    val all = v.products(c)
    val troops = rows(all.collect { case k: TroopKind => k })
    val (great, plain) = all.collect { case b: Building => b }.partition(_.unique)
    def part(title: String, rows: Vector[Widget]): Vector[Widget] =
      if(rows.isEmpty) Vector.empty else Label.rich(s"{~$title}").textSize(13f) +: rows
    Column.of(part("The Great Lantern: three parts, and the game is won", rows(great)) ++
        part("People and soldiers", troops) ++
      part("Buildings", rows(plain)), gap = 5f)
  }
}
