package kindlemark

import java.nio.file.Paths

import _root_.sgl.Input.Keys
import kindlemark.game._

/** Draws scenes of the game to files, to look at. */
object Capture {
  def main(args: Array[String]): Unit = {
    val out = Paths.get(args(0))
    val only = args.drop(1).toSet
    def want(n: String): Boolean = only.isEmpty || only(n)
    val h = new Headless()
    h.start()
    h.step(30)
    val rules = h.art.rules
    if(want("title")) {
      h.save(out, "title")
      h.clickTitle("New game")
      h.step(5)
      h.save(out, "setup")
    }
    if(want("guide")) {
      h.open(Worlds.fresh(rules), 0)
      h.step(60)
      h.save(out, "guide0")
      h.clickTile(h.play.v.myTroops.find(t => h.play.v.kind(t).founds).get.tile)
      h.step(30)
      h.save(out, "guide1")
      h.key(Keys.B)
      h.settle()
      h.save(out, "guide2")
      h.clickTile(h.play.v.myCities.head.tile)
      h.step(40)
      h.save(out, "guide3")
    }
    if(want("play")) {
      h.open(Worlds.grown(rules, 52))
      h.step(60)
      h.save(out, "play")
      h.key(Keys.Tab)
      h.step(30)
      h.save(out, "chosen")
      h.key(Keys.Escape)
      for((k, n) <- Vector(Keys.R -> "science", Keys.N -> "nations", Keys.H -> "help", Keys.M -> "menu")) {
        h.key(k)
        h.step(4)
        h.save(out, n)
        if(n == "help") { h.clickText("Land"); h.save(out, "helpland"); h.clickText("Soldiers"); h.save(out,
            "helpsoldiers") }
        h.key(Keys.Escape)
      }
      h.play.openCity(h.play.v.myCities.head.id)
      h.step(40)
      h.save(out, "city")
      h.key(Keys.Escape)
      h.play.v.met.headOption.foreach { o =>
        h.play.tell(core.Ask.Met(o))
        h.step(4)
        h.save(out, "met")
      }
    }
    if(want("night")) {
      h.open(Worlds.grown(rules, 41))
      h.step(60)
      h.save(out, "night")
    }
    if(want("ending")) {
      h.open(Worlds.finished(rules))
      h.settle()
      h.save(out, "ending")
    }
    h.stop()
    println("done")
  }
}
