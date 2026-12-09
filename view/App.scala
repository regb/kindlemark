package kindlemark
package core

import scala.collection.mutable

import sgl.{AudioProvider, FontFace, SaveComponent}
import sgl.engine.gameobject._
import sgl.engine.gameobject.render2d.{Render2DModule, Texture2D}
import kindlemark.game.Rules
import sgl.ui.{Ink, Skin, Theme, Typeface}
import sgl.engine.gameobject.ui.PainterSurface
import sgl.util.Loader

/** What scenes need of the platform. */
trait Services {
  def density: Float
  def load(context: GameContext)(using Scope): Loader[Art]
  def play(sound: String, volume: Float = 1f): Unit
  /** Fades to a music: "title", "lit", "dark", or "" for silence. */
  def music(name: String): Unit
  /** Whether nothing can be heard, whatever is set: no sound could be loaded. */
  def silent: Boolean
  def updateAudio(dt: Float, settings: Settings): Unit
  def read(name: String): Option[String]
  def write(name: String, value: String): Unit
  def seed(): Long
  def exit(): Unit
}

/** Every picture, the fonts, and the rules. */
final class Art(textures: Map[String, Texture2D], titleFont: FontFace, figures: String, val rules: Rules) {
  def apply(name: String): Texture2D =
    textures.getOrElse(name, throw new NoSuchElementException(s"No picture $name"))
  // Asked for over and over, with the same answers.
  private val found = textures.map { case (name, t) => name -> Option(t) }
  def find(name: String): Option[Texture2D] = found.getOrElse(name, None)
  /** Those that were cut close, by name: what was cut away, and what is left. */
  val frames: Map[String, Frame] = figures.linesIterator.map(_.split(' ')).collect {
    case Array(name, x, y, w, h) => name -> new Frame(apply(name), x.toFloat, y.toFloat, w.toFloat, h.toFloat)
  }.toMap
  val casts = new Casts(frames.get)
  def series(name: String): Array[Texture2D] = Array.tabulate(3)(i => apply(name + i))

  def newSurface(): PainterSurface = {
    new PainterSurface(find, f => if(f == Typeface.Title) Some(titleFont) else None)
  }
}

object Looks {
  private def skin(name: String, fill: Int): Skin = Skin(fill = Ink.argb(fill), image = Some("p_" + name))
  // The colors the toolkit had before it became plain: of firelight on dark slate.
  val theme: Theme = Theme(
    text = Ink.argb(0xfff1e6cf), dim = Ink.argb(0xffa99f8c), good = Ink.argb(0xff8fd67a), bad = Ink.argb(0xfff07a62),
    accent = Ink.argb(0xffffc764), focus = Ink.argb(0xffffe0a0), scrollbar = Ink.argb(0x88ffe6b0),
    panel = skin("panel", 0xee17202c), inset = skin("inset", 0xaa0a1018),
    button = skin("button", 0xff2b3a4b), buttonHover = skin("buttonhover", 0xff39506a),
    buttonDown = skin("buttondown", 0xff1d2936), buttonOff = skin("buttonoff", 0xff1b222b),
    buttonOn = skin("buttonon", 0xff6d5326), tooltip = skin("tooltip", 0xf50d131b)
  )
}

/** A 4X game of light and dark. */
trait AbstractApp extends OpenGLGameObjectApp with AssetsProvider with Sheet {
  this: AudioProvider with SaveComponent =>

  /** The scene to open once everything is loaded. Replaced by tests. */
  protected def firstScene: Scene = new TitleScene
  protected def newSeed: Long = System.currentTimeMillis

  private object services extends Services {
    private val sounds = mutable.Map.empty[String, Loader[Audio.Sound]]
    private val tracks = mutable.Map.empty[String, Loader[Audio.Music]]
    private val levels = mutable.Map.empty[String, Float].withDefaultValue(0f)
    private var wanted = ""
    private var volume = 0.8f
    private var lastMusic = -1f

    def startLoading(): Unit = {
      Vector(
        "click" -> Assets.audio.click, "select" -> Assets.audio.select, "march" -> Assets.audio.march,
        "clash" -> Assets.audio.clash, "shot" -> Assets.audio.shot, "loose" -> Assets.audio.loose,
        "fall" -> Assets.audio.fall, "found" -> Assets.audio.found, "built" -> Assets.audio.built,
        "lore" -> Assets.audio.lore, "turn" -> Assets.audio.turn, "night" -> Assets.audio.night,
        "dawn" -> Assets.audio.dawn, "war" -> Assets.audio.war, "peace" -> Assets.audio.peace,
        "warning" -> Assets.audio.warning, "snuff" -> Assets.audio.snuff, "win" -> Assets.audio.win,
        "lose" -> Assets.audio.lose
      ).foreach { case (name, asset) => sounds(name) = Audio.loadSound(asset) }
      Vector(
        "title" -> Assets.audio.musicTitle, "lit" -> Assets.audio.musicLit, "dark" -> Assets.audio.musicDark
      ).foreach { case (name, asset) =>
        tracks(name) = Audio.loadMusic(asset).map { m => m.setLooping(true); m }
      }
    }
    override def density: Float = scala.math.max(1f, Window.logicalPpi / 160f)

    override def load(context: GameContext)(using Scope): Loader[Art] = {
      val renderer = context.engine.renderer
      val textures = sheet.map { case (name, asset) =>
        name -> renderer.loadTexture2D(asset)
      }
      val images = Loader.combine(textures.map { case (_, t) => renderer.whenReady(t) })
      val texts = Loader.combine(Vector(Assets.text.game, Assets.text.figures).map(System.loadText))
      val title = renderer.loadFont(Assets.font.dejaVuSerifBold)
      images.flatMap(_ => texts).flatMap(loaded => title.map(font => (loaded, font))).map { case (loaded, font) =>
        val text = loaded.toVector.map(_.mkString("\n"))
        new Art(textures.toMap, font, text(1), Rules.read(text(0)))
      }
    }

    // A sound that could not load is one that is not heard.
    override def play(sound: String, gain: Float): Unit =
      sounds.get(sound).flatMap(_.value).flatMap(_.toOption).foreach { s => val _ = s.play(gain * volume) }
    override def music(name: String): Unit = wanted = name
    override def silent: Boolean =
      sounds.nonEmpty && sounds.valuesIterator.forall(_.value.exists(_.isFailure))
    override def updateAudio(dt: Float, settings: Settings): Unit = {
      volume = settings.sound
      val changed = settings.music != lastMusic
      lastMusic = settings.music
      for((name, loader) <- tracks; track <- loader.value.flatMap(_.toOption)) {
        val before = levels(name)
        val goal = if(name == wanted) 1f else 0f
        if(before != goal || changed) {
          val step = dt / 2.5f
          val now = if(goal > before) scala.math.min(goal, before + step) else scala.math.max(goal, before - step)
          levels(name) = now
          track.setVolume(now * settings.music)
          if(before == 0f && now > 0f) track.play()
          if(before > 0f && now == 0f) track.stop()
        }
      }
    }
    override def read(name: String): Option[String] = Save.getString(name).filter(_.nonEmpty)
    override def write(name: String, value: String): Unit = Save.putString(name, value)
    override def seed(): Long = newSeed
    override def exit(): Unit = System.exit()
  }

  override def configure(builder: GameBuilder): Unit = {
    services.startLoading()
    builder
      .install(Render2DModule)
      .setGlobal(ClearColor(0.016f, 0.02f, 0.035f, 1f))
      .setGlobal[Services](services)
      .setInitialScene(new BootScene(() => firstScene))
  }
}

/** Loads the pictures, which then stay. */
private final class BootScene(next: () => Scene) extends AsyncScene[Art] {
  override def preload(context: GameContext)(using Scope): Loader[Art] =
    context.global[Services].load(context)(using context.world.globalScope)
  override def load(context: GameContext, art: Art)(using Scope): Unit = {
    context.world.globals.set(art)
    context.world.globals.set(new Settings(context.global[Services]))
    context.runtime.loadScene(next())
  }
}
