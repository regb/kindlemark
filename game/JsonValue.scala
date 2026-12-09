package kindlemark.game

/** JSON as a plain value, which can be read and written on every platform.
  *
  * Unlike [[sgl.util.JsonProvider]], it needs no provider: code that knows
  * nothing of an application, such as the rules of a game or the format of its
  * saves, can use it.
  */
enum JsonValue {
  case Null
  case Bool(value: Boolean)
  case Num(value: Double)
  case Str(value: String)
  case Arr(values: Vector[JsonValue])
  /** Fields keep the order they were written in. */
  case Obj(fields: Vector[(String, JsonValue)])

  /** A field of an object, or `Null`. */
  def apply(name: String): JsonValue = this match {
    case _: Obj => lookup.getOrElse(name, Null)
    case _ => Null
  }
  private lazy val lookup: Map[String, JsonValue] = this match {
    case Obj(fields) => fields.toMap
    case _ => Map.empty
  }
  def has(name: String): Boolean = lookup.contains(name)
  def isNull: Boolean = this == Null

  def string: String = this match {
    case Str(s) => s
    case other => throw new JsonException(s"Expected a string, got ${other.write}")
  }
  def double: Double = this match {
    case Num(n) => n
    case other => throw new JsonException(s"Expected a number, got ${other.write}")
  }
  def int: Int = double.toInt
  def float: Float = double.toFloat
  def boolean: Boolean = this match {
    case Bool(b) => b
    case other => throw new JsonException(s"Expected a boolean, got ${other.write}")
  }
  /** The elements of an array. Nothing has none. */
  def items: Vector[JsonValue] = this match {
    case Arr(values) => values
    case Null => Vector.empty
    case other => throw new JsonException(s"Expected an array, got ${other.write}")
  }
  /** The fields of an object. Nothing has none. */
  def entries: Vector[(String, JsonValue)] = this match {
    case Obj(fields) => fields
    case Null => Vector.empty
    case other => throw new JsonException(s"Expected an object, got ${other.write}")
  }
  def stringOr(other: String): String = if(isNull) other else string
  def intOr(other: Int): Int = if(isNull) other else int
  def doubleOr(other: Double): Double = if(isNull) other else double
  def booleanOr(other: Boolean): Boolean = if(isNull) other else boolean
  def strings: Vector[String] = items.map(_.string)
  def ints: Vector[Int] = items.map(_.int)

  /** As text, without spaces. */
  def write: String = {
    val out = new java.lang.StringBuilder
    JsonValue.write(this, out)
    out.toString
  }
}

final class JsonException(message: String) extends RuntimeException(message)

object JsonValue {
  def obj(fields: (String, JsonValue)*): JsonValue = Obj(fields.toVector)
  def arr(values: Iterable[JsonValue]): JsonValue = Arr(values.toVector)
  def strings(values: Iterable[String]): JsonValue = Arr(values.iterator.map(Str(_)).toVector)
  def ints(values: Iterable[Int]): JsonValue = Arr(values.iterator.map(i => Num(i.toDouble)).toVector)

  given Conversion[String, JsonValue] = Str(_)
  given Conversion[Int, JsonValue] = i => Num(i.toDouble)
  given Conversion[Double, JsonValue] = Num(_)
  given Conversion[Boolean, JsonValue] = Bool(_)

  private def write(value: JsonValue, out: java.lang.StringBuilder): Unit = value match {
    case Null => val _ = out.append("null")
    case Bool(b) => val _ = out.append(if(b) "true" else "false")
    case Num(n) =>
      if(n.isNaN || n.isInfinite) throw new JsonException(s"JSON has no number $n")
      // Whole numbers look the same on every platform.
      val _ = if(n == n.toLong.toDouble && scala.math.abs(n) < 1e15) out.append(n.toLong.toString) else out.append(n.toString)
    case Str(s) => writeString(s, out)
    case Arr(values) =>
      val _ = out.append('[')
      var i = 0
      while(i < values.length) {
        if(i > 0) { val _ = out.append(',') }
        write(values(i), out)
        i += 1
      }
      val _ = out.append(']')
    case Obj(fields) =>
      val _ = out.append('{')
      var i = 0
      while(i < fields.length) {
        if(i > 0) { val _ = out.append(',') }
        writeString(fields(i)._1, out)
        val _ = out.append(':')
        write(fields(i)._2, out)
        i += 1
      }
      val _ = out.append('}')
  }
  private def writeString(s: String, out: java.lang.StringBuilder): Unit = {
    val _ = out.append('"')
    var i = 0
    while(i < s.length) {
      val c = s.charAt(i)
      val _ = c match {
        case '"' => out.append("\\\"")
        case '\\' => out.append("\\\\")
        case '\n' => out.append("\\n")
        case '\r' => out.append("\\r")
        case '\t' => out.append("\\t")
        case _ if c < ' ' =>
          val hex = Integer.toHexString(c.toInt)
          out.append("\\u").append("0" * (4 - hex.length)).append(hex)
        case _ => out.append(c)
      }
      i += 1
    }
    val _ = out.append('"')
  }

  /** Reads JSON. Lines that start with `//` are skipped, for files people edit. */
  def parse(text: String): JsonValue = {
    val parser = new Parser(text)
    val value = parser.value()
    parser.end()
    value
  }

  private final class Parser(in: String) {
    private var at = 0
    private def fail(what: String): Nothing = {
      val before = in.take(at)
      throw new JsonException(s"$what at line ${before.count(_ == '\n') + 1}, column ${at - before.lastIndexOf('\n')}")
    }
    private def space(): Unit = {
      var more = true
      while(more && at < in.length) in.charAt(at) match {
        case ' ' | '\n' | '\r' | '\t' => at += 1
        case '/' if in.startsWith("//", at) => while(at < in.length && in.charAt(at) != '\n') at += 1
        case _ => more = false
      }
    }
    def end(): Unit = {
      space()
      if(at < in.length) fail("Unexpected text after the value")
    }
    private def literal(word: String, v: JsonValue): JsonValue =
      if(in.startsWith(word, at)) { at += word.length; v } else fail("Unexpected word")
    def value(): JsonValue = {
      space()
      if(at >= in.length) fail("Unexpected end")
      in.charAt(at) match {
        case '{' => obj()
        case '[' => arr()
        case '"' => Str(string())
        case 't' => literal("true", Bool(true))
        case 'f' => literal("false", Bool(false))
        case 'n' => literal("null", Null)
        case c if c == '-' || (c >= '0' && c <= '9') => number()
        case c => fail(s"Unexpected '$c'")
      }
    }
    private def number(): JsonValue = {
      val from = at
      while(at < in.length && "+-.eE0123456789".indexOf(in.charAt(at).toInt) >= 0) at += 1
      in.substring(from, at).toDoubleOption match {
        case Some(n) => Num(n)
        case None => fail("Not a number")
      }
    }
    private def arr(): JsonValue = {
      at += 1
      val values = Vector.newBuilder[JsonValue]
      space()
      if(at < in.length && in.charAt(at) == ']') at += 1
      else {
        var more = true
        while(more) {
          values += value()
          space()
          if(at >= in.length) fail("Unexpected end of an array")
          in.charAt(at) match {
            case ',' => at += 1
            case ']' => at += 1; more = false
            case c => fail(s"Unexpected '$c' in an array")
          }
        }
      }
      Arr(values.result())
    }
    private def obj(): JsonValue = {
      at += 1
      val fields = Vector.newBuilder[(String, JsonValue)]
      space()
      if(at < in.length && in.charAt(at) == '}') at += 1
      else {
        var more = true
        while(more) {
          space()
          if(at >= in.length || in.charAt(at) != '"') fail("Expected the name of a field")
          val name = string()
          space()
          if(at >= in.length || in.charAt(at) != ':') fail("Expected ':'")
          at += 1
          fields += ((name, value()))
          space()
          if(at >= in.length) fail("Unexpected end of an object")
          in.charAt(at) match {
            case ',' => at += 1
            case '}' => at += 1; more = false
            case c => fail(s"Unexpected '$c' in an object")
          }
        }
      }
      Obj(fields.result())
    }
    private def string(): String = {
      at += 1
      // Most strings have nothing to unescape.
      val from = at
      while(at < in.length && in.charAt(at) != '"' && in.charAt(at) != '\\') at += 1
      if(at < in.length && in.charAt(at) == '"') {
        val s = in.substring(from, at)
        at += 1
        s
      } else {
        val out = new java.lang.StringBuilder
        val _ = out.append(in, from, at)
        var more = true
        while(more) {
          if(at >= in.length) fail("Unexpected end of a string")
          in.charAt(at) match {
            case '"' => at += 1; more = false
            case '\\' =>
              if(at + 1 >= in.length) fail("Unexpected end of a string")
              in.charAt(at + 1) match {
                case 'n' => val _ = out.append('\n')
                case 't' => val _ = out.append('\t')
                case 'r' => val _ = out.append('\r')
                case 'b' => val _ = out.append('\b')
                case 'f' => val _ = out.append('\f')
                case 'u' =>
                  val hex = in.slice(at + 2, at + 6)
                  if(hex.length < 4 || !hex.forall(c => Character.digit(c, 16) >= 0)) fail("Not a character")
                  val _ = out.append(Integer.parseInt(hex, 16).toChar)
                  at += 4
                case c @ ('"' | '\\' | '/') => val _ = out.append(c)
                case c => fail(s"Unexpected escape '$c'")
              }
              at += 2
            case c => val _ = out.append(c); at += 1
          }
        }
        out.toString
      }
    }
  }
}
