package kindlemark.game

/** Numbers that must not be mistaken for one another. */
opaque type Tile <: Int = Int
object Tile {
  def apply(index: Int): Tile = index
  given Ordering[Tile] = Ordering.Int
}

opaque type CityId <: Int = Int
object CityId {
  def apply(number: Int): CityId = number
  given Ordering[CityId] = Ordering.Int
}

opaque type TroopId <: Int = Int
object TroopId {
  def apply(number: Int): TroopId = number
  given Ordering[TroopId] = Ordering.Int
}

/** The place of a player in the order of turns. The last one is the dark. */
opaque type PlayerId <: Int = Int
object PlayerId {
  def apply(number: Int): PlayerId = number
  given Ordering[PlayerId] = Ordering.Int
}
