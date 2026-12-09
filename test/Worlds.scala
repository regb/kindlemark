package kindlemark.game

/** Games to look at. */
object Worlds {
  def fresh(rules: Rules, seed: Long = 5): Session = Session.start(rules, Options(seed, rivalPercent = 60))
  /** One that has played itself for a while. */
  def grown(rules: Rules, turns: Int, seed: Long = 3): Session = {
    val s = Session.start(rules, Options(seed))
    while(s.state.turn < turns && s.state.ending.isEmpty) if(s.isBusy) s.step() else s.stepForMe()
    while(s.isBusy) s.step()
    val _ = s.takeEvents()
    // As it would be begun again: for a person, with nothing to take back.
    Session.load(rules, s.save)
  }
  /** As large as they get, with everything known. */
  def vast(rules: Rules, turns: Int): Session = {
    val s = Session.start(rules, Options(3, 100, 62, rivals = 7))
    val from = System.nanoTime
    while(s.state.turn < turns && s.state.ending.isEmpty) if(s.isBusy) s.step() else s.stepForMe()
    while(s.isBusy) s.step()
    println(f"$turns turns of a vast world: ${(System.nanoTime - from) / 1e9}%.1f s, " +
      s"${s.state.cities.size} cities, ${s.state.troops.size} troops")
    val all = scala.collection.immutable.BitSet.fromSpecific(0 until s.state.grid.size)
    Session.load(rules, Session(s.state.copy(players = s.state.players.map(_.copy(explored = all)))).save)
  }
  def state(s: Session): State = s.state
  /** A game in which something has been changed by hand. */
  def changed(s: Session)(f: State => State): Session = Session(f(s.state))
  def finished(rules: Rules): Session = {
    val s = Session.start(rules, Options(2))
    while(s.state.ending.isEmpty) if(s.isBusy) s.step() else s.stepForMe()
    Session.load(rules, s.save)
  }
}
