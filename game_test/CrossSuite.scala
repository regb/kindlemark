package kindlemark.game

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

import org.scalatest.funsuite.AnyFunSuite

class CrossSuite extends AnyFunSuite {
  test("a game that is played, saved and read again is the same, and tells of itself for other platforms to compare") {
    val text = new String(Files.readAllBytes(Paths.get("assets/text/game.json")),
        StandardCharsets.UTF_8)
    for(seed <- 1 to 3) {
      val told = CrossCheck.fingerprint(text, seed)
      info(told)
      val parts = told.split(' ')
      assert(parts(3) == parts(4))
    }
  }
}
