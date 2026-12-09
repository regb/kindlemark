package kindlemark
package core

import kindlemark.game._

/** What a hint points at. */
enum Pointer {
  case Nowhere
  /** A part of the interface, by its key. */
  case Part(key: String)
  case Place(tile: Tile)
  case One(troop: TroopId)
  /** The name of a city. */
  case Town(city: CityId)
}
/** What to do now, and where. */
final case class Hint(text: String, at: Pointer)

/** One thing to learn: it is over as soon as it is done, however one did it. */
final case class Lesson(title: String, why: String, done: Play => Boolean, hint: Play => Hint)

/** Shows how to play, one thing at a time. It only looks at the game, so one
  * can do something else at any time, and it goes on from there.
  */
final class Guide(play: Play, start: Int) {
  private var at = start
  def index: Int = at
  def isOver: Boolean = at >= Guide.lessons.size
  def skip(): Unit = at = Guide.lessons.size
  def again(): Unit = { at = 0; update() }
  def lesson: Option[Lesson] = if(isOver || !play.settings.guide) None else Some(Guide.lessons(at))
  def update(): Unit = while(!isOver && Guide.lessons(at).done(play)) at += 1
  /** What to do now. While others act there is nothing to do. */
  def hint: Option[Hint] = if(play.isBusy) None else lesson.map(_.hint(play))
}

object Guide {
  import Pointer._

  private def settler(p: Play): Option[Troop] = p.v.myTroops.find(p.v.kind(_).founds)
  private def worker(p: Play): Option[Troop] = p.v.myTroops.find(p.v.kind(_).builds)
  private def soldiers(p: Play): Vector[Troop] =
    p.v.myTroops.filter(t => p.v.kind(t).isSoldier && !p.v.kind(t).explores)
  private def queued(p: Play, id: String): Boolean = p.v.myCities.exists(_.queue.contains(id))

  /** Lets time go by: the big button, or what it is that it wants. */
  private def carryOn(p: Play, why: String): Hint = p.pending.map(_.need) match {
    case Some(Need.Study) => p.v.techs.minByOption(_.cost).fold(Hint(why, Nowhere))(x => study(p, x.id))
    case Some(Need.Make(c)) if p.screen.contains(Screen.City(c.id)) =>
      val some = p.v.products(c)
      val good = some.find { case b: Building => !b.unique; case _ => false }.orElse(some.find(_.id == "warrior"))
      good.fold(Hint(why, Nowhere))(x => Hint(s"${c.name} has nothing to make. ${x.name} would be good: press it.",
          Part(s"make:${x.id}")))
    case Some(Need.Make(c)) => onMap(p)(Hint(s"${c.name} has nothing to make. Click its name.", Town(c.id)))
    case Some(Need.Order(t)) =>
      val k = p.v.kind(t)
      val (what, key) = if(k.builds) ("Work alone", "auto") else if(k.explores) ("Explore alone",
          "auto") else if(k.isSoldier) ("Guard", "guard") else ("Sleep", "sleep")
      chosen(p, t, k.name.toLowerCase)(Hint(s"Your ${k.name.toLowerCase} wait for orders. Press $what.",
          Part(s"do:$key")))
    case None => onMap(p)(Hint(s"$why Press the big button at the bottom right to go on.", Part("next")))
  }
  /** First things first: a screen that is in the way is closed. */
  private def onMap(p: Play)(hint: => Hint): Hint =
    if(p.open.isEmpty) hint else Hint("Close this screen.", Part("close"))
  /** Has someone chosen before something is done with them. */
  private def chosen(p: Play, t: Troop, who: String)(hint: => Hint): Hint = onMap(p) {
    if(p.troop.exists(_.id == t.id)) hint else Hint(s"Click your $who to choose them.", One(t.id))
  }
  /** Has someone who is chosen do something, once they can. */
  private def does(p: Play, t: Troop, who: String, button: String, say: String): Hint =
    if(t.moves <= 0) carryOn(p, s"Your $who have done what they can this turn.")
    else chosen(p, t, who)(Hint(say, Part(s"do:$button")))
  /** Has someone go somewhere, over as many turns as it takes. */
  private def go(p: Play, t: Troop, who: String, to: Tile, what: String): Hint =
    if(t.order.contains(Order.Goto(to)) || t.moves == 0) carryOn(p, s"Your $who need more time to get there.")
    else chosen(p, t, who)(Hint(s"$what: click the marked tile${if(p.canClickTo(to)) "" else " with the right button"}.", Place(to)))
  private def make(p: Play, id: String): Hint = {
    val name = p.v.rules.product(id).fold(id)(_.name)
    p.screen match {
      case Some(Screen.City(_)) => Hint(s"Press $name in the list.", Part(s"make:$id"))
      case Some(_) => Hint("Close this screen.", Part("close"))
      case None => p.v.myCities.headOption match {
        case Some(c) => Hint(s"Click the name of your city, ${c.name}.", Town(c.id))
        case None => Hint("First you need a city.", Nowhere)
      }
    }
  }
  private def study(p: Play, id: String): Hint = p.screen match {
    case Some(Screen.Research) => Hint(s"Press ${p.v.rules.tech(id).name}.", Part(s"tech:$id"))
    case Some(_) => Hint("Close this screen.", Part("close"))
    case None => Hint("Press the science button at the top.", Part("research"))
  }
  private def wait(p: Play, id: String): Hint =
    carryOn(p, s"Your city is making ${p.v.rules.product(id).fold(id)(_.name)}.")

  val lessons: Vector[Lesson] = Vector(
    Lesson("Found your city",
      "You lead a small nation in a dark world. Only land that is lit can be used, and a city lights the land around it.",
      p => p.v.myCities.nonEmpty,
      p => settler(p).fold(Hint("", Nowhere)) { t =>
        does(p, t, "settlers", "found", "Press Found a city, at the bottom left.")
      }),
    Lesson("Have it make something",
      "A city turns the land around it into [bread] food, so that it grows, and [craft] production, to make things with.",
      p => p.v.myCities.exists(_.queue.nonEmpty) || p.v.turn > 5,
      p => make(p, "scout")),
    Lesson("Choose what to study",
      "[lore] science brings new buildings, soldiers and ways to use land. You study one thing at a time.",
      p => p.v.player.researching.nonEmpty || p.v.player.techs.nonEmpty || p.v.turn > 5,
      p => study(p, "storage")),
    Lesson("Build a farm",
      "Workers improve land that is yours: the land within your border. Food makes cities grow.",
      p => worker(p).forall(t => t.auto || t.order.exists { case _: Order.Improving => true; case _ => false }) ||
        p.v.turn > 8 || p.v.grid.tiles.exists(t => p.v.ownerAt(t).contains(p.v.me) && p.v.improvement(t).nonEmpty),
      p => worker(p).fold(Hint("", Nowhere)) { t =>
        def farm(at: Tile): Boolean = p.v.improvementsAt(at).exists(_.id == "terrace")
        val best = p.v.grid.within(t.tile, 5).filter(n => farm(n) && !p.v.troopsAt(n).exists(_.id != t.id))
          .sortBy(n => (p.v.grid.distance(n, t.tile), -p.v.yields(n).food, n: Int)).headOption
        best match {
          case Some(at) if at == t.tile =>
            does(p, t, "workers", "improve:terrace", "Press Farm, at the bottom left.")
          case Some(at) => go(p, t, "workers", at, "This is good land for a farm")
          case None => carryOn(p, "There is nothing to farm yet.")
        }
      }),
    Lesson("Look around",
      "You do not know what is out there. Tiles you can reach this turn are outlined in blue.",
      p => p.v.turn > 1 || soldiers(p).forall(t => t.moves < p.v.kind(t).moves || t.order.nonEmpty),
      p => soldiers(p).headOption.fold(Hint("", Nowhere)) { t =>
        chosen(p, t, "warriors") {
          val edge = p.choice.toVector.flatMap(_.reach)
            .maxByOption(n => (p.v.grid.within(n, 3).count(x => !p.v.knows(x)), p.v.grid.distance(n, t.tile), n: Int))
          Hint("Click an outlined tile, and they go there.", edge.fold(Nowhere)(Place(_)))
        }
      }),
    Lesson("End the turn",
      "When all have done what they can, the turn ends, and the others play theirs.",
      p => p.v.turn >= 2,
      p => onMap(p)(Hint("Press the big button at the bottom right. It always shows what is left to do.",
          Part("next")))),
    Lesson("Send out scouts",
      "Scouts carry a light, and can explore by themselves.",
      p => p.v.myTroops.exists(t => p.v.kind(t).explores && (t.auto || t.order.nonEmpty)) || p.v.turn > 12,
      p => p.v.myTroops.find(p.v.kind(_).explores) match {
        case Some(t) => does(p, t, "scouts", "auto", "Press Explore alone.")
        case None => if(queued(p, "scout")) wait(p, "scout") else make(p, "scout")
      }),
    Lesson("Be ready for the night",
      "Every ten days there are four nights. Your light shrinks by a tile, and things come out of the dark. By day they burn away.",
      p => p.v.turn > 16 || p.v.myCities.forall(c => guarded(p, c)),
      p => p.v.myCities.find(c => !guarded(p, c)).fold(Hint("", Nowhere)) { c =>
        val free = soldiers(p).filter(t => !p.v.myCities.exists(x => x.id != c.id && x.tile == t.tile))
          .minByOption(t => (p.v.grid.distance(t.tile, c.tile), t.id: Int))
        free match {
          case Some(t) if t.tile == c.tile =>
            does(p, t, "soldiers", "guard", s"Press Guard, so that they keep ${c.name} safe.")
          case Some(t) => go(p, t, "soldiers", c.tile, s"${c.name} needs someone to guard it")
          case None => if(queued(p, "warrior")) wait(p, "warrior") else make(p, "warrior")
        }
      }),
    Lesson("Make settlers",
      "One city is not enough to win. A second one makes everything go twice as fast.",
      p => settler(p).nonEmpty || p.v.myCities.size >= 2 || p.v.turn > 35,
      p => if(queued(p, "settler")) wait(p, "settler") else make(p, "settler")),
    Lesson("Found a second city",
      "Cities are at least four tiles apart. Good places are marked while settlers are chosen.",
      p => p.v.myCities.size >= 2 || p.v.turn > 40,
      p => settler(p) match {
        case None => if(queued(p, "settler")) wait(p, "settler") else make(p, "settler")
        case Some(t) =>
          p.v.sites(t.tile).headOption match {
            case Some(at) if at != t.tile => go(p, t, "settlers", at, "This is a good place for a city")
            case _ => does(p, t, "settlers", "found", "Press Found a city.")
          }
      }),
    Lesson("Study Lampcraft",
      "It allows lamp posts, which light more land and so make it yours, and lamp houses, with which a city shines further.",
      p => p.v.player.techs("lamps") || p.v.turn > 40,
      p => if(p.v.player.researching.contains("lamps")) carryOn(p, "Lampcraft is being studied.") else study(p,
          "lamps")),
    Lesson("Grow your light",
      "Workers can put a lamp post at the edge of your land, or just outside of it. The land around it becomes yours.",
      p => p.v.turn > 32 || p.v.grid.tiles.exists(t =>
        p.v.ownerAt(t).contains(p.v.me) && p.v.improvement(t).exists(_.light > 0)),
      p => worker(p) match {
        case None => if(queued(p, "worker")) wait(p, "worker") else make(p, "worker")
        case Some(t) =>
          def post(at: Tile): Boolean = p.v.improvementsAt(at).exists(_.light > 0)
          def gain(at: Tile): Int = p.v.grid.within(at, 2).count(n => p.v.ownerAt(n).isEmpty && p.v.knows(n))
          val best = p.v.grid.within(t.tile, 6).filter(n => post(n) && !p.v.troopsAt(n).exists(_.id != t.id))
            .maxByOption(n => (gain(n) * 2 - p.v.grid.distance(n, t.tile), -(n: Int)))
          best match {
            case _ if t.order.exists { case _: Order.Improving => true; case _ => false } =>
              carryOn(p, "Your workers are busy.")
            case Some(at) if at == t.tile =>
              does(p, t, "workers", "improve:beacon", "Press Lamp post.")
            case Some(at) => go(p, t, "workers", at, "A lamp post would do well here")
            case None => carryOn(p, "There is no place for a lamp post now.")
          }
      }),
    Lesson("Now it is up to you",
      "You win by building the three parts of the Great Lantern, or by taking every other city. When time runs out, the highest score wins. Help, at the top, tells you everything else.",
      _ => false,
      _ => Hint("Press Done when you have read this.", Part("guide:done")))
  )
  private def guarded(p: Play, c: City): Boolean =
    p.v.troopsAt(c.tile).exists(t => p.v.kind(t).isSoldier && t.order.contains(Order.Fortified))
}
