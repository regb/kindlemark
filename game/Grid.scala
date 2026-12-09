package kindlemark.game

import scala.collection.mutable

/** Hexagons with a point up, in rows of which odd ones are shifted right. The
  * world is a band: its east meets its west. Tiles are numbered row by row.
  */
final class Grid(val width: Int, val height: Int) {
  require(width >= 8 && width % 2 == 0 && height >= 4, s"A grid cannot be $width by $height")

  val size: Int = width * height
  def tiles: Iterator[Tile] = Iterator.range(0, size).map(Tile(_))
  def x(t: Tile): Int = t % width
  def y(t: Tile): Int = t / width

  /** The tile of a column, which goes around, and of a row, which may not exist. */
  def at(x: Int, y: Int): Option[Tile] =
    if(y < 0 || y >= height) None else Some(Tile(y * width + java.lang.Math.floorMod(x, width)))

  /** What lies on each side: east, south east, south west, west, north west, north east. */
  private val sides: Array[Vector[Option[Tile]]] = Array.tabulate(size) { i =>
    val (cx, cy) = (i % width, i / width)
    val odd = cy & 1
    Vector(at(cx + 1, cy), at(cx + odd, cy + 1), at(cx + odd - 1, cy + 1), at(cx - 1, cy), at(cx + odd - 1, cy - 1),
        at(cx + odd, cy - 1))
  }
  private val near: Array[Vector[Tile]] = sides.map(_.flatten)

  def side(t: Tile, direction: Int): Option[Tile] = sides(t)(direction)
  def neighbors(t: Tile): Vector[Tile] = near(t)

  def distance(a: Tile, b: Tile): Int = {
    val (ay, by) = (y(a), y(b))
    // Axial coordinates, in which a distance is a sum.
    val aq = x(a) - (ay - (ay & 1)) / 2
    val bq = x(b) - (by - (by & 1)) / 2
    val dr = by - ay
    def along(dq: Int): Int = (Math.abs(dq) + Math.abs(dr) + Math.abs(dq + dr)) / 2
    Math.min(along(bq - aq), Math.min(along(bq - aq + width), along(bq - aq - width)))
  }

  private val discs = mutable.HashMap.empty[(Int, Int), Vector[Tile]]
  /** Every tile within a distance, the closest first. */
  def within(center: Tile, radius: Int): Vector[Tile] = discs.getOrElseUpdate((center, radius), {
    val found = mutable.LinkedHashSet[Tile](center)
    var edge = Vector(center)
    for(_ <- 1 to radius) {
      edge = edge.flatMap(neighbors).distinct.filterNot(found.contains)
      found ++= edge
    }
    found.toVector
  })
}
