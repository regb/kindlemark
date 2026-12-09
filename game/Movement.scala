package kindlemark.game

import scala.collection.immutable.BitSet
import scala.collection.mutable

/** Who can go where, and how. All of it can be asked by anyone who knows only
  * some of the land: what is not known is taken to be open.
  */
object Movement {
  /** Whether someone could ever stand on such ground. */
  def canStand(s: State, p: PlayerId, kind: TroopKind, t: Tile): Boolean = {
    val terrain = s.terrain(t)
    if(terrain.blocked) false
    else if(kind.water) terrain.water || s.cityAt(t).exists(_.owner == p)
    else !terrain.water
  }
  private def foreign(s: State, p: PlayerId, t: Tile): Boolean = s.troopsAt(t).exists(_.owner != p) ||
      s.cityAt(t).exists(_.owner != p)
  private def taken(s: State, p: PlayerId, kind: TroopKind, t: Tile, but: Option[TroopId]): Boolean =
    s.troopsAt(t).exists(x => x.owner == p && s.kind(x).role == kind.role && !but.contains(x.id))

  /** Whether someone can stop on a tile now: one soldier and one civilian of one player share it. */
  def canStop(s: State, p: PlayerId, kind: TroopKind, t: Tile, but: Option[TroopId] = None): Boolean =
    canStand(s, p, kind, t) && !foreign(s, p, t) && !taken(s, p, kind, t, but)

  /** Where a new one could stand: on a tile, or beside it. */
  private[game] def room(s: State, p: PlayerId, kind: TroopKind, t: Tile, near: Boolean): Option[Tile] =
    (t +: (if(near) s.grid.neighbors(t) else Vector.empty)).find(canStop(s, p, kind, _))

  def stepCost(s: State, t: Tile): Int = if(s.isRough(t) && s.cityAt(t).isEmpty) 2 else 1

  /** The land as a player knows it. */
  private final class Known(s: State, p: PlayerId, troop: Troop) {
    private val kind = s.kind(troop)
    private val explored = if(s.player(p).isDark) BitSet.fromSpecific(0 until s.grid.size) else s.player(p).explored
    private val seen = s.visible(p)
    def cost(t: Tile): Int = if(explored(t)) stepCost(s, t) else 1
    def passable(t: Tile): Boolean =
      !explored(t) || (canStand(s, p, kind, t) && !(seen(t) && s.troopsAt(t).exists(_.owner != p)) &&
          !s.cityAt(t).exists(_.owner != p))
    def stoppable(t: Tile): Boolean = !explored(t) || (passable(t) && !taken(s, p, kind, t, Some(troop.id)))
  }

  /** The shortest way, without the tile one stands on. */
  def path(s: State, troop: Troop, to: Tile): Option[Vector[Tile]] = {
    val known = new Known(s, troop.owner, troop)
    if(to == troop.tile || !known.stoppable(to)) None
    else {
      val (_, came) = search(s, troop, known, Int.MaxValue, Some(to))
      if(!came.contains(to)) None
      else Some(Vector.unfold(to)(t => if(t == troop.tile) None else Some((t, came(t)))).reverse)
    }
  }

  /** Where one could stop this turn, and with how many moves left. */
  def reach(s: State, troop: Troop): Map[Tile, Int] =
    if(troop.moves <= 0) Map.empty
    else {
      val known = new Known(s, troop.owner, troop)
      val (cost, _) = search(s, troop, known, troop.moves, None)
      cost.iterator.collect { case (t, c) if t != troop.tile &&
          known.stoppable(t) => t -> Math.max(0, troop.moves - c) }.toMap
    }

  // The last step may cost more than is left: whoever has any moves can go on by one.
  private def search(s: State, troop: Troop, known: Known, budget: Int,
      goal: Option[Tile]): (mutable.HashMap[Tile, Int], mutable.HashMap[Tile, Tile]) = {
    val cost = mutable.HashMap(troop.tile -> 0)
    val came = mutable.HashMap.empty[Tile, Tile]
    val open = mutable.PriorityQueue((0, troop.tile))(using Ordering.by[(Int, Tile),
        (Int, Int)](e => (-e._1, -(e._2: Int))))
    var done = false
    while(open.nonEmpty && !done) {
      val (c, t) = open.dequeue()
      if(goal.contains(t)) done = true
      else if(c == cost(t) && c < budget) s.grid.neighbors(t).foreach { n =>
        if(known.passable(n)) {
          val next = c + known.cost(n)
          if(next < cost.getOrElse(n, Int.MaxValue)) {
            cost(n) = next
            came(n) = t
            open.enqueue((next, n))
          }
        }
      }
    }
    (cost, came)
  }

  /** Goes as far along a way as moves last, and stops where a foe comes into sight. Whether it went at all. */
  private[game] def follow(ch: Change, id: TroopId, way: Vector[Tile]): Boolean = {
    val start = ch.state.troops(id)
    val kind = ch.state.kind(start)
    var at = start.tile
    var left = start.moves
    var steps = Vector.empty[Tile]
    // The furthest one can stop at, and what is left there.
    var stop = (0, start.moves)
    val it = way.iterator
    var going = true
    while(going && left > 0 && it.hasNext) {
      val next = it.next()
      if(!s0(ch).grid.neighbors(at).contains(next) || !canStand(s0(ch), start.owner, kind, next) ||
          foreign(s0(ch), start.owner, next)) going = false
      else {
        left = Math.max(0, left - stepCost(s0(ch), next))
        at = next
        steps :+= next
        if(!taken(s0(ch), start.owner, kind, next, Some(id))) {
          stop = (steps.size, left)
          val before = foesSeen(s0(ch), start.owner)
          ch.troop(id)(_.copy(tile = next))
          ch.look(start.owner)
          if(!foesSeen(s0(ch), start.owner).subsetOf(before)) going = false
        }
      }
    }
    val gone = steps.take(stop._1)
    if(gone.nonEmpty) {
      ch.troop(id)(_.copy(tile = gone.last, moves = stop._2, dug = 0))
      ch.emit(Event.Moved(id, start.tile +: gone))
      true
    } else false
  }
  private def s0(ch: Change): State = ch.state
  private def foesSeen(s: State, p: PlayerId): Set[TroopId] = {
    val seen = s.visible(p)
    s.troops.valuesIterator.filter(t => seen(t.tile) && s.atWar(t.owner, p) && s.kind(t).isSoldier).map(_.id).toSet
  }
}
