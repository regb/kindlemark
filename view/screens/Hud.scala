package kindlemark
package core

import kindlemark.game._
import sgl.engine.gameobject.Color
import sgl.ui._
import sgl.engine.gameobject.ui.PainterDrawing

/** What is always there. */
final class Hud(play: Play) {
  private val t = Looks.theme
  private def v: PlayerView = play.v

  /** With nothing over it, there is also what concerns the land. */
  def apply(open: Boolean): Widget = {
    val corners =
      if(!open) Nil
      else Seq(Anchor(left, 0f, 1f, 12f), Anchor(right, 1f, 1f, 12f), Anchor(Box.pad(news, 12f, 56f), 1f, 0f))
    Stack((Anchor(top, 0.5f, 0f) +: corners)*)
  }

  // ------------------------------------------------------------------ top

  private def top: Widget = {
    val p = v.player
    val study = p.researching.map(v.rules.tech) match {
      case Some(tech) =>
        val left = Describe.turnsFor(tech.cost - p.science,
            v.sciencePerTurn).fold("")(n => s"  {~${Describe.turns(n)}}")
        Seq(Label.rich(s"[lore] ${tech.name}$left"), Bar(p.science.toFloat / tech.cost, Ink.argb(0xff4f8ad0)).width(90f))
      case None if v.myCities.isEmpty => Seq(Label.rich("[lore] {~no city yet}"))
      case None => Seq(Label.rich("[lore] {*Choose what to study}"))
    }
    val sky = Box.pad(Row(Picture(if(v.isNight) "dread" else "sun", 22f), Label.rich(Describe.clock(v))), 6f, 0f)
      .tooltip("Ten days, then four nights. At night the light of cities reaches a tile less far, and creatures come " +
        "out of the dark. By day they burn away.")
    val row = Row.of(Seq(
      Label.rich(s"[trade] {*${p.gold}}  ${Describe.toned(v.balance)}").tooltipRich(goldTip),
      Button.plain(Row.of(study), pad = 6f)(play.toggle(Screen.Research)).key("research")
        .tooltipRich(s"Our cities make ${v.sciencePerTurn} [lore] science each turn. Press to choose what to study."),
      Gap.grow,
      sky,
      Label.rich(s"Turn {*${scala.math.min(v.turn, v.options.turns)}} of ${v.options.turns}"),
      Gap.grow,
      Button("Science")(play.toggle(Screen.Research)),
      Button("Nations")(play.toggle(Screen.Nations)).key("nations"),
      Button("Help")(play.toggle(Screen.Help)).key("help"),
      Button("Menu")(play.toggle(Screen.Menu)).key("menu")
    ), gap = 14f)
    Box(Box.pad(row, 8f, 0f), t.panel, 5f).width(10000f)
  }
  private def goldTip: String = {
    val made = v.myCities.map(v.account(_).total.gold).sum
    val buildings = v.myCities.map(_.buildings.size).sum
    val pay = made - buildings - v.balance
    s"Cities make {+$made} [trade] gold each turn.\nBuildings cost {-$buildings}.\nSoldiers cost {-$pay}." +
      "\n{~Gold can finish at once what a city is making.}"
  }

  // --------------------------------------------------------------- bottom left

  private def left: Widget = {
    val land = play.hover.filter(v.knows).orElse(play.troop.map(_.tile)).map(tileInfo)
    Column.of(land.toSeq ++ play.troop.map(troopPanel), gap = 8f, cross = Some(0f))
  }
  private def tileInfo(at: Tile): Widget = {
    val ground = v.terrain(at).fold("Unknown")(_.name)
    val more = (v.cover(at).map(_.name) ++ v.resource(at).map(r => s"[f_${r.id}] ${r.name}") ++
      v.improvement(at).map(_.name)).mkString(", ")
    val gives = Describe.yields(v.yields(at))
    val whose = v.ownerAt(at) match {
      case Some(o) if o == v.me => "Our land"
      case Some(o) => s"Land of ${Banner.name(v, o)}"
      case None => "Nobody's land"
    }
    val light = if(!v.sees(at)) "not in sight" else if(v.isLit(at)) "lit" else "{-dark}"
    val others = v.troopsAt(at).filter(_.owner != v.me).map { x =>
      val foe = if(v.atWar(x.owner)) "{-" else "{~"
      s"$foe${v.kind(x).name} of ${if(v.isDark(x.owner)) "the dark" else Banner.name(v, x.owner)}, ${x.health}% health}"
    }
    val lines = Vector(s"{*$ground}${if(more.nonEmpty) ", " + more else ""}") ++
      (if(gives.nonEmpty && !v.terrain(at).exists(_.blocked)) Vector(s"Gives $gives") else Vector.empty) ++
      Vector(s"{~$whose, }$light") ++ others
    Box(Label.rich(lines.mkString("\n")), t.panel, 12f).maxWidth(360f)
  }
  private def troopPanel(x: Troop): Widget = {
    val k = v.kind(x)
    val rgb = Banner.rgb(v, x.owner)
    val face = Drawing(64f, 64f)((s, b) => Banner.troop(s, play.art, k, rgb, b.x, b.y, b.width, play.time))
    val facts = Vector(s"[steps] ${x.moves}/${k.moves}", s"[vigor] ${x.health}%") ++
      (if(k.isSoldier) Vector(s"[might] ${k.strength}") else Vector.empty) ++
      (if(k.isRanged) Vector(s"[target] ${k.range}") else Vector.empty)
    val head = Row(
      face,
      Column.of(Seq(Label.rich(k.name).textSize(19f).bold.color(t.accent), Label.rich(facts.mkString("   "))) ++
        (if(x.owner == v.me) Seq(Label.rich(Describe.order(v, x)))
         else Seq(Label.rich(if(k.dark) "{-A creature of the dark}" else Banner.name(v, x.owner)))), gap = 1f).grow(),
      Button("X")(play.select(None)).align(0f)
    )
    val body = if(x.owner != v.me) Nil else {
      val actions = Actions.of(v, x).map { a =>
        val tip = s"{*${a.label}}  {~key ${a.key}}\n${a.tip}" + a.refusal.fold("")(r => s"\n{-${r.reason}}")
        Button.of(Row.of(Seq(Picture(a.icon, 22f), Label.rich(a.label)), gap = 6f), enabled = a.refusal.isEmpty,
            pad = 7f)(play.order(a.command))
          .key(s"do:${a.id}").tooltipRich(tip)
      }
      val go = Button.of(Row.of(Seq(Picture("flagicon", 22f), Label.rich("Go to")), gap = 6f), on = play.aiming, pad = 7f) {
        play.aiming = !play.aiming
      }.key("do:goto").tooltipRich("{*Go to}  {~key G}\nThen click where. They go on by themselves for as long as it takes." +
        "\n{~The right mouse button does the same at once.}")
      val away = Button.of(Picture("disband", 22f),
          pad = 7f)(play.sure(s"Send our ${k.name.toLowerCase} home for good?", "Send them home",
          Command.Disband(x.id)))
        .key("do:disband").tooltip("Sends them home for good.")
      val undo =
        if(play.canUndo) Seq(Button.of(Picture("undo", 22f), pad = 7f)(play.undo()).tooltipRich("{*Take back}  {~key Z}"))
        else Nil
      val how = if(play.aiming) Seq(Label.rich("{*Click where they are to go.}")) else Nil
      Seq(Wrap(actions ++ Seq(go) ++ undo :+ away, 6f)) ++ how
    }
    Box(Column.of(head +: body, gap = 8f), t.panel, 12f).width(420f)
  }

  // -------------------------------------------------------------- bottom right

  private def right: Widget = Column.of(Seq(minimap, next), gap = 8f)
  private def next: Widget = {
    val (icon, text, hint) = play.pending match {
      case _ if play.isBusy => ("hour", "Others play", "")
      case Some(p) => (p.icon, p.text, "Enter")
      case None => ("skip", "End the turn", "Enter")
    }
    val ready = !play.isBusy && v.isActive
    Button.of(
      Row.of(Seq(Picture(icon, 34f), Column.of(Seq({ val l = Label.rich(text).textSize(17f).bold; if(play.pending.isEmpty) l.color(t.accent) else l }) ++
        (if(hint.nonEmpty) Seq(Label.rich(s"{~or press $hint}").textSize(12f)) else Nil), gap = 0f)), gap = 10f),
      enabled = ready, on = ready && play.pending.isEmpty, pad = 11f
    )(play.proceed()).key("next").width(270f)
  }
  private def minimap: Widget = {
    val g = play.g
    val w = 246f
    val h = w * g.height / (g.width + 0.5f)
    // Told where the pointer is in units of the interface, from the top left.
    val touch = (x: Float, y: Float) => {
      g.at((x / w * g.width).toInt, scala.math.max(0, scala.math.min(g.height - 1, (y / h * g.height).toInt)))
        .foreach(play.eye.lookAt)
    }
    Box(PainterDrawing(w, h) { (p, b, _) =>
      val (x, y, cw, ch) = (b.x, b.y, b.width, b.height)
      p.rect(x, y, cw, ch, Color.hex(0x05070c))
      p.baked(play.map.minimap, x, y, cw / (g.width + 0.5f))
      // What one looks at.
      val seen = play.eye.view
      val (ew, eh) = (seen.x / Geo.width(g) * cw, seen.y / Geo.height(g) * ch)
      val (ex, ey) = (x + play.eye.x / Geo.width(g) * cw - ew / 2f, y + play.eye.y / Geo.height(g) * ch - eh / 2f)
      val c = Color.hex(0xffe6b0, 0.9f)
      for(shift <- Seq(-cw, 0f, cw)) {
        p.line(ex + shift, ey, ex + shift + ew, ey, 1.5f, c)
        p.line(ex + shift, ey + eh, ex + shift + ew, ey + eh, 1.5f, c)
        p.line(ex + shift, ey, ex + shift, ey + eh, 1.5f, c)
        p.line(ex + shift + ew, ey, ex + shift + ew, ey + eh, 1.5f, c)
      }
    }.onPointer(touch), t.panel, 12f)
  }

  // ------------------------------------------------------------------ news

  private def news: Widget = Column.of(play.news.map { n =>
    val line = Box(Row.of(Seq(Picture(n.icon, 20f), Label.rich(n.text).textSize(14f).maxWidth(270f)), gap = 8f), t.inset, 7f)
    Button.plain(line, pad = 1f) {
      n.tile.foreach(play.eye.lookAt)
      play.news = play.news.filterNot(_ eq n)
    }.onSecondary(play.news = play.news.filterNot(_ eq n)).align(1f)
  }, gap = 3f, cross = Some(1f))

  def toast: Widget = Anchor(Drawing(700f, 60f) { (s, b) =>
    val (x, y, w, h) = (b.x, b.y, b.width, b.height)
    if(play.toastAge < 2.6f && play.toast.nonEmpty) {
      val a = scala.math.min(1f, (2.6f - play.toastAge) * 2f)
      val size = 24f
      val tw = s.textWidth(play.toast, size, Typeface.Bold)
      s.rect(x + (w - tw) / 2f - 22f, y + 6f, tw + 44f, h - 14f, Ink.rgb(0x0a0e14, 0.78f * a))
      s.text(play.toast, x + (w - tw) / 2f, y + (h - s.lineHeight(size, Typeface.Bold)) / 2f - 1f, size,
        Ink.rgb(0xffe0a0, a), Typeface.Bold)
    }
  }, 0.5f, 0.14f)
}

/** What to do now, and an arrow to where. */
final class GuideView(play: Play) {
  private val t = Looks.theme

  def layers: Seq[Layer] = play.guide.lesson.toSeq.flatMap { l =>
    val wide = play.screenSize.x / play.scale >= 1250f
    val panel = if(play.screen.isEmpty || wide) Seq(Layer("guide", side(l), level = Level.Popup)) else Nil
    panel :+ Layer("pointer", Drawing(1f, 1f)((s, _) => point(s)), level = Level.Popup)
  }
  private def side(l: Lesson): Widget = {
    val last = play.guide.index == Guide.lessons.size - 1
    val buttons =
      if(last) Seq(Button("Done")(play.guide.skip()).key("guide:done"))
      else Seq(Button.plain(Label.rich("{~Hide the guide}").textSize(13f))(hide()))
    val hint = play.hint.map(h => Label.rich(h.text).textSize(16f).bold.color(t.accent)).toSeq
    val panel = Box(Column.of(
      Seq(Row(Label.rich(s"{~First steps  ${play.guide.index + 1} / ${Guide.lessons.size}}").textSize(13f), Gap.grow),
        Label.title(l.title, 22f), Label.rich(l.why)) ++ hint ++ Seq(Row.of(Gap.grow +: buttons)), gap = 7f), t.panel, 16f)
      .width(330f)
    Anchor(Box.pad(panel, 12f, 56f), 0f, 0f)
  }
  private def hide(): Unit = {
    play.settings.guide = false
    play.settings.save()
    play.say("The guide is in the Options")
  }
  private def point(s: Surface): Unit = play.hint.map(_.at).collect { case Pointer.Part(key) => key }
    .flatMap(play.ui.boundsOfKey).foreach { case Bounds(x, y, w, h) =>
      val wave = scala.math.sin(play.time * 5f).toFloat
      val c = Ink.rgb(0xffd060, 0.75f + 0.25f * wave)
      val m = 4f + wave * 2f
      s.rect(x - m, y - m, w + m * 2f, 3f, c)
      s.rect(x - m, y + h + m - 3f, w + m * 2f, 3f, c)
      s.rect(x - m, y - m, 3f, h + m * 2f, c)
      s.rect(x + w + m - 3f, y - m, 3f, h + m * 2f, c)
      // From above, or from below what is at the top.
      val down = y > 120f
      val tip = if(down) y - m - 6f - wave * 4f else y + h + m + 6f + wave * 4f
      val d = if(down) -1f else 1f
      val cx = x + w / 2f
      for((color, width) <- Seq((Ink.argb(0xb0000000), 11f), (Ink.argb(0xffffd060), 6f))) {
        s.line(cx, tip, cx, tip + d * 38f, width, color)
        s.line(cx, tip, cx - 14f, tip + d * 15f, width, color)
        s.line(cx, tip, cx + 14f, tip + d * 15f, width, color)
      }
    }
}
