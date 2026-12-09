package kindlemark.game

/** Plays a game and tells its fingerprint, to compare platforms by. */
object CrossCheck {
  def fingerprint(rulesText: String, seed: Int): String = {
    val session = Session(MapMaker.game(Rules.read(rulesText), Options(seed.toLong)))
    while(session.state.ending.isEmpty) if(session.isBusy) session.step() else session.stepForMe()
    val read = Codec.read(Rules.read(rulesText), Codec.write(session.state))
    s"$seed ${session.state.turn} ${session.journal.size} ${session.state.fingerprint} ${read.fingerprint}"
  }
}
