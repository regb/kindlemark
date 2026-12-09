package kindlemark.game

/** Chance that is the same on every platform: whole numbers only, and all of it
  * in one number, which is kept with the state of a game.
  */
private[game] final class Dice(private var state: Long) {
  def seed: Long = state

  private def next(): Long = {
    state += 0x9E3779B97F4A7C15L
    var z = state
    z = (z ^ (z >>> 30)) * 0xBF58476D1CE4E5B9L
    z = (z ^ (z >>> 27)) * 0x94D049BB133111EBL
    z ^ (z >>> 31)
  }
  /** From 0 up to, but not, a number. */
  def below(n: Int): Int = ((next() >>> 33) % n).toInt
  def between(low: Int, high: Int): Int = low + below(high - low + 1)
  def chance(percent: Int): Boolean = below(100) < percent
  def pick[A](from: IndexedSeq[A]): A = from(below(from.size))
  def shuffled[A](all: Seq[A]): Vector[A] = {
    val a = all.toBuffer
    for(i <- a.indices.reverse.dropRight(1)) {
      val j = below(i + 1)
      val was = a(i)
      a(i) = a(j)
      a(j) = was
    }
    a.toVector
  }
}
