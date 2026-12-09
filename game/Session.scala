package kindlemark.game

/** A game that is being played by one person: what they do goes through it,
  * and what others do is played out in steps small enough to go between two
  * frames. Whoever shows a game sees it through [[view]], and no other way.
  */
final class Session private(initial: State) {
  private var now = initial
  private var shown: PlayerView = null
  private var done = Vector.empty[(PlayerId, Command)]
  private var past = List.empty[State]
  private var news = Vector.empty[Event]
  private var refused = 0

  val me: PlayerId = initial.players.find(_.human).fold(PlayerId(0))(_.id)
  private[game] def state: State = now
  /** The game as the person knows it. The same one until something happens. */
  def view: PlayerView = {
    if(shown == null || !shown.isOf(now)) shown = new PlayerView(now, me)
    shown
  }
  /** Everything that was done since the game began or was loaded. */
  private[game] def journal: Vector[(PlayerId, Command)] = done
  /** How often someone who is not a person asked for what cannot be done. */
  private[game] def refusals: Int = refused

  def save: String = Codec.write(now)

  /** Those of the person who go about their work by themselves, and have yet to. */
  private def errand: Option[Troop] =
    if(now.active != me) None else now.troopsOf(me).find(t => t.auto && t.moves > 0 && t.order.isEmpty)
  /** Whether it is for others to act, or for those who act by themselves. */
  def isBusy: Boolean = now.ending.isEmpty && (now.active != me || errand.nonEmpty)

  /** Hands over what the person has witnessed since the last time. */
  def takeEvents(): Vector[Event] = { val e = news; news = Vector.empty; e }

  /** Does what the person asks for, or says why not. */
  def submit(command: Command): Either[Refusal, Unit] = run(me, command).map { before =>
    // What has shown something new, or let chance decide, cannot be taken back.
    val told = before.seed != now.seed || before.player(me).explored != now.player(me).explored ||
      before.active != now.active || before.relations.size != now.relations.size
    past = if(told) Nil else before :: past.take(19)
  }
  def canUndo: Boolean = past.nonEmpty && !isBusy
  def undo(): Unit = if(canUndo) {
    now = past.head
    past = past.tail
    done = done.dropRight(1)
  }

  /** Does one thing that is not for the person to decide. */
  def step(): Unit = if(isBusy) {
    if(now.active != me) act(now.active)
    else errand.foreach { t =>
      past = Nil
      val c = Ai.errand(view, t).getOrElse(Command.Skip(t.id))
      if(run(me, c).isLeft) {
        refused += 1
        val _ = run(me, Command.Wake(t.id))
      }
    }
  }
  /** Does one thing for the person, as the others would. */
  def stepForMe(): Unit = if(now.ending.isEmpty && now.active == me) act(me)

  private def act(p: PlayerId): Unit = {
    val c = Ai.next(new PlayerView(now, p))
    if(run(p, c).isLeft) {
      // It must not stop the game, but tests do not let it pass.
      refused += 1
      val _ = run(p, Command.EndTurn)
    }
  }
  private def run(p: PlayerId, c: Command): Either[Refusal, State] = Engine.run(now, p, c).map { o =>
    val before = now
    now = o.state
    news = news ++ o.events.filter(Witness(before, now, me, _))
    done = done :+ (p -> c)
    before
  }
}

object Session {
  private[game] def apply(s: State): Session = new Session(s)

  def start(rules: Rules, options: Options): Session = new Session(MapMaker.game(rules, options))
  /** Goes on with a game that was saved. Throws [[Codec.Unreadable]]. */
  def load(rules: Rules, saved: String): Session = new Session(Codec.read(rules, saved))

  /** The state that a journal leads to. */
  private[game] def replay(from: State, journal: Vector[(PlayerId, Command)]): Either[Refusal, State] =
    journal.foldLeft[Either[Refusal, State]](Right(from)) { case (s, (p, c)) =>
      s.flatMap(Engine.run(_, p, c).map(_.state))
    }
}

/** Who gets to know what has happened. */
private[game] object Witness {
  def apply(before: State, after: State, p: PlayerId, e: Event): Boolean = {
    val (was, is) = (before.visible(p), after.visible(p))
    def sees(t: Tile): Boolean = was(t) || is(t)
    def troop(id: TroopId): Option[Troop] = before.troops.get(id).orElse(after.troops.get(id))
    def mine(id: TroopId): Boolean = troop(id).exists(_.owner == p) || after.troops.get(id).exists(_.owner == p)
    def city(id: CityId): Option[City] = after.cities.get(id).orElse(before.cities.get(id))
    def myCity(id: CityId): Boolean =
      city(id).exists(_.owner == p) || before.cities.get(id).exists(_.owner == p)
    def knowsCity(id: CityId): Boolean = myCity(id) || city(id).exists(c => sees(c.tile))
    e match {
      case Event.Moved(id, path) => mine(id) || path.exists(sees)
      case Event.Fought(by, on, from, to, _, _, _) => mine(by) || on.exists(mine) || sees(from) || sees(to)
      case Event.Fell(id, t) => mine(id) || sees(t)
      case Event.Captured(id, by) => by == p || mine(id) || troop(id).exists(t => sees(t.tile))
      case Event.Founded(c) => knowsCity(c)
      case Event.Taken(c, from, by) => from == p || by == p || knowsCity(c)
      case Event.Ravaged(c) => knowsCity(c)
      case Event.Grew(c) => myCity(c)
      case Event.Starved(c) => myCity(c)
      // Great works are heard of everywhere.
      case Event.Made(c, what) =>
        myCity(c) || (after.rules.product(what).exists { case b: Building => b.unique; case _ => false } &&
          city(c).exists(x => after.haveMet(p, x.owner)))
      case Event.Improved(t, _) => sees(t)
      case Event.Discovered(q, _) => q == p
      case Event.Arrived(id, t) => mine(id) || sees(t)
      case Event.Met(a, b) => a == p || b == p
      case Event.WarDeclared(a, b) => both(after, p, a, b)
      case Event.Agreed(a, b, _) => both(after, p, a, b)
      case Event.Offered(o) => o.from == p || o.to == p
      case Event.Declined(o) => o.from == p || o.to == p
      case Event.Broke(q, _) => q == p
      case Event.Perished(q) => q == p || after.haveMet(p, q)
      case Event.TurnBegan(q) => q == p
      case Event.NightFell(_) | Event.DayBroke(_) | Event.Ended(_) => true
    }
  }
  /** What nations make of each other is known to those who know one of them. */
  private def both(s: State, p: PlayerId, a: PlayerId, b: PlayerId): Boolean =
    a == p || b == p || (s.haveMet(p, a) && s.haveMet(p, b))
}
