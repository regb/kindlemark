package kindlemark
package core

import sgl.ui.{Drawing, Ink, Surface}

/** A leader, alive: they breathe, blink, look about, and show what they think of what is said. */
object Portrait {
  // Where the parts lie in the whole, as tools/Portraits.java cuts them.
  private val (w, h) = (320f, 400f)
  private val eyes = (84f, 118f, 152f, 74f)
  private val mouth = (104f, 206f, 112f, 56f)

  /** `regard` is what they think of who looks at them, and `since` how long ago they began to speak, in seconds. */
  def apply(nation: Int, width: Float, regard: Double = 0, since: => Float = 99f)(time: => Float): Drawing = {
    val height = width * h / w
    Drawing(width, height) { (s, b) => draw(s, nation, b.x, b.y, b.width, b.height, regard, time, since) }
  }

  private def draw(s: Surface, n: Int, x: Float, y: Float, cw: Float, ch: Float, regard: Double, time: Float,
      since: Float): Unit = s.clipped(x, y, cw, ch) {
    val k = cw / w
    val own = time + n * 3.7f
    val breath = scala.math.sin(own * 1.35f).toFloat
    val sway = scala.math.sin(own * 0.43f).toFloat
    val name = s"leader$n"
    // What is far moves against what is near.
    s.image(name + "_place", x - 10f * k - sway * 3f * k, y - 10f * k, cw + 20f * k, ch + 20f * k)
    val flicker = 0.75f + 0.14f * scala.math.sin(time * 7.3f).toFloat + 0.11f * scala.math.sin(time * 12.7f + 1f).toFloat
    s.image("soft", x + cw * 0.55f, y - ch * 0.1f, cw * 0.9f, ch * 0.8f, Ink.rgb(0xffb050, flicker * 46 / 255f))
    val big = 1.015f + 0.004f * breath
    val fx = x - cw * (big - 1f) / 2f + sway * 1.6f * k
    val fy = y - ch * (big - 1f) + (1.2f - 0.9f * breath) * k
    def part(id: String, box: (Float, Float, Float, Float)): Unit = s.image(name + id, fx + box._1 * k * big,
        fy + box._2 * k * big, box._3 * k * big, box._4 * k * big)
    s.image(name, fx, fy, cw * big, ch * big)
    val mood = if(regard >= 15) "glad" else if(regard <= -15) "stern" else ""
    // Blinks come when they will, sometimes two at once.
    val turn = (own / 3.4f).toInt
    val at = own - turn * 3.4f - noise(turn, n) * 2.2f
    val lid = if(at > 0f && at < 0.16f || (noise(turn, n + 9) > 0.7f && at > 0.3f && at < 0.44f)) { if(at > 0.04f &&
        at < 0.12f || at > 0.34f && at < 0.4f) 2 else 1 } else 0
    val aside = noise((own / 1.7f).toInt, n + 4) > 0.82f && since > 4f
    val look = mood match {
      case "" => if(lid == 2) "shut" else if(lid == 1) "half" else if(aside) "aside" else ""
      case m => if(lid == 2) m + "shut" else if(lid == 1 && m == "glad") "gladshut" else m
    }
    if(look.nonEmpty) part("_e_" + look, eyes)
    val speaks = since < 2.6f
    val beat = (time * 9f).toInt
    val lips = if(!speaks || noise(beat, n + 2) < 0.34f) mood else if(mood.nonEmpty) mood + "say" else if(noise(beat,
        n + 5) < 0.5f) "say" else "sayo"
    if(lips.nonEmpty) part("_m_" + lips, mouth)
    // Sparks of the lamp.
    var i = 0
    while(i < 9) {
      val u = (time * (0.05f + (i % 4) * 0.017f) + i * 0.37f) % 1f
      val px = x + cw * ((i * 0.618f + 0.05f * scala.math.sin(time * 0.7f + i).toFloat) % 1f)
      val size = (4f + i % 3 * 2f) * k * 1.4f
      s.image("spark", px, y + ch * (1f - u), size, size, Ink.rgb(0xffc878, scala.math.sin(u * 3.14f).toFloat * 190 / 255f))
      i += 1
    }
    // A frame.
    s.gradient(x, y + ch * 0.8f, cw, ch * 0.2f, Ink.Clear, Ink.argb(0x99000000))
    val edge = Ink.argb(0xffb08a4a)
    s.rect(x, y, cw, 2f, edge); s.rect(x, y + ch - 2f, cw, 2f, edge); s.rect(x, y, 2f, ch, edge); s.rect(x + cw - 2f,
        y, 2f, ch, edge)
  }
  private def noise(i: Int, j: Int): Float = {
    val v = (i * 374761393 + j * 668265263) ^ 0x5bd1e995
    (((v ^ (v >>> 13)) * 1274126177 >>> 8) & 0xffff) / 65535f
  }
}
