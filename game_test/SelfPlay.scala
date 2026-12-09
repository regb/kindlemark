package kindlemark.game

/** Plays whole games by themselves, and tells how they went. */
object SelfPlay {
  def main(args: Array[String]): Unit = {
    val games = args.headOption.fold(6)(_.toInt)
    // What rivals make of what they could: the first player is the person.
    val rivals = args.lift(1).fold(100)(_.toInt)
    // Whether the person does only the obvious.
    val beginner = args.lift(2).contains("beginner")
    for(seed <- 1 to games) {
      val session = Session.start(Fixtures.rules, Options(seed.toLong, rivalPercent = rivals))
      var slowest = 0L
      val begin = System.nanoTime
      var last = 0
      var wars = 0
      var taken = 0
      while(session.state.ending.isEmpty) {
        val from = System.nanoTime
        if(session.isBusy) session.step() else if(beginner) obvious(session) else session.stepForMe()
        slowest = Math.max(slowest, System.nanoTime - from)
        session.takeEvents().foreach { case _: Event.WarDeclared => wars += 1; case _: Event.Taken => taken += 1; case _ => () }
        val s = session.state
        if((s.turn % 30 == 0 || s.turn == 15) && s.turn != last) {
          last = s.turn
          println(f"  turn ${s.turn}%3d " + s.nations.map(p =>
            s"${if(p.alive) "" else "x"}${s.citiesOf(p.id).size}c ${s.citiesOf(p.id).map(_.population).sum}p ${p.techs.size}t ${s.troopsOf(p.id).count(t => s.kind(t).isSoldier)}s ${p.gold}g").mkString(" | ") +
            s" | dark ${s.troopsOf(s.dark.id).size} lamps ${s.improvements.count(_._2 == "beacon")}")
        }
      }
      val s = session.state
      println(f"seed $seed: ${s.ending.get} at turn ${s.turn}, $wars wars, $taken cities taken, ${session.journal.size} commands, ${session.refusals} refused, " +
        f"${(System.nanoTime - begin) / 1e9}%.1f s, slowest step ${slowest / 1e6}%.1f ms, save ${Codec.write(s).length / 1024} KB, ${s.fingerprint}%x")
    }
  }

  /** Builds and studies whatever is cheapest, has workers work alone, and everyone else stay where they are. */
  private def obvious(session: Session): Unit = {
    val v = session.view
    val idle = v.myTroops.find(t => t.moves > 0 && t.order.isEmpty && !t.auto)
    val command =
      v.offers.headOption.map(o => Command.Reply(o.from, o.treaty, accept = true))
        .orElse(if(v.player.researching.nonEmpty) None else v.techs.minByOption(_.cost).map(t => Command.Research(t.id)))
        .orElse(v.myCities.find(_.queue.isEmpty).map { c =>
          val soldiers = v.myTroops.count(t => v.kind(t).isSoldier && !v.kind(t).explores)
          val want =
            if(soldiers < v.myCities.size) "warrior"
            else if(v.myCities.size + v.myTroops.count(v.kind(_).founds) < 3 && c.population > 1) "settler"
            else if(v.myTroops.count(v.kind(_).builds) < 2) "worker"
            else v.products(c).collect { case b: Building => b }.minByOption(_.cost).fold("warrior")(_.id)
          Command.Enqueue(c.id, want)
        })
        .orElse(idle.map { t =>
          val k = v.kind(t)
          if(k.founds) Vector(Command.Found(t.id)).filter(_ => v.myCities.isEmpty ||
              v.sites(t.tile).headOption.contains(t.tile))
            .find(v.allows).orElse(v.sites(t.tile).headOption.map(Command.Move(t.id,
                _)).filter(v.allows)).getOrElse(Command.Skip(t.id))
          else if(k.builds || k.explores) Command.Automate(t.id)
          else {
            val bare = v.myCities.filter(c => !v.troopsAt(c.tile).exists(o => v.kind(o).isSoldier)).map(c => Command.Move(t.id, c.tile))
            bare.find(v.allows).getOrElse(Command.Fortify(t.id))
          }
        })
    if(session.submit(command.getOrElse(Command.EndTurn)).isLeft) { val _ = session.submit(Command.EndTurn) }
  }
}
