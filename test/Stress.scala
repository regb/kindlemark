package kindlemark

import _root_.sgl.Input.Keys
import kindlemark.game.{Session, Worlds}

/** How much the engine takes: frames of a large world, late in a game. */
object Stress {
  def main(args: Array[String]): Unit = {
    val turns = args.headOption.fold(80)(_.toInt)
    // A small screen leaves little for a rasterizer in software to fill, so that
    // what is measured is mostly the game and the engine.
    val small = args.lift(1).contains("small")
    val h = if(small) new Headless(340, 200) else new Headless()
    val k = if(small) 0.25f else 1f
    h.start()
    val session = Worlds.vast(h.art.rules, turns)
    val save = session.save
    val s = System.nanoTime
    for(_ <- 0 until 5) session.save
    val r = System.nanoTime
    for(_ <- 0 until 5) Session.load(h.art.rules, save)
    println(f"a save: ${save.length / 1024} KB, written in ${(r - s) / 5e6}%.0f ms, read in ${(System.nanoTime - r) / 5e6}%.0f ms")
    h.open(session)
    if(small) h.settings.scale = 0.34f
    val p = h.play
    h.step(60)
    p.eye.zoomTo(0.9f * k)
    def time(name: String, frames: Int)(each: => Unit): Unit = {
      h.step(20)
      val times = Array.fill(frames) {
        each
        val from = System.nanoTime
        h.step()
        (System.nanoTime - from) / 1e6
      }.sorted
      println(f"$name%-34s median ${times(frames / 2)}%6.1f ms   worst ${times.last}%6.1f ms")
    }
    time("the world, as close as usual", 80)(())
    p.eye.zoomTo(0.3f * k)
    h.step(80)
    time("all of it, from far", 80)(())
    p.eye.zoomTo(0.9f * k)
    h.step(80)
    time("moving about", 80)(p.eye.pan(60f * k, 0f))
    time("the interface, anew every frame", 60)(p.ui.changed())
    time("the land, looked over every frame", 20)(p.redraw())
    h.key(Keys.R)
    time("science, anew every frame", 60)(p.ui.changed())
    h.key(Keys.Escape)
    p.openCity(p.v.myCities.head.id)
    time("a city, anew every frame", 60)(p.ui.changed())
    h.key(Keys.Escape)
    p.endTurn()
    val from = System.nanoTime
    var worst = 0.0
    var frames = 0
    while(p.isBusy) {
      val f = System.nanoTime
      h.step()
      worst = math.max(worst, (System.nanoTime - f) / 1e6)
      frames += 1
    }
    println(f"a turn of everyone: ${(System.nanoTime - from) / 1e6}%.0f ms in $frames frames, worst $worst%.1f ms")
    h.stop()
  }
}
