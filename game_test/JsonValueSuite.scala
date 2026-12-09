package kindlemark.game

import org.scalatest.funsuite.AnyFunSuite

class JsonValueSuite extends AnyFunSuite {
  import JsonValue._

  test("what is written is read back") {
    val value = Obj(Vector(
      "name" -> Str("a \"quoted\"\\ name\n\t\u0001 é 光"), "n" -> Num(-12.5), "big" -> Num(123456789012.0), "yes" -> Bool(true),
      "nothing" -> Null, "list" -> Arr(Vector(Num(1), Arr(Vector.empty), Obj(Vector.empty)))
    ))
    assert(parse(value.write) == value)
    assert(parse(value.write).write == value.write)
  }
  test("whole numbers have no fraction") {
    assert(Arr(Vector(Num(3), Num(-0.5), Num(1e12))).write == "[3,-0.5,1000000000000]")
    intercept[JsonException](Num(Double.NaN).write)
  }
  test("escapes, spaces and comments") {
    assert(parse(" { \"a\" : \"\\u00e9\\/\\n\" , // a comment\n \"b\":[ ] } ") == obj("a" -> Str("é/\n"), "b" -> Arr(Vector.empty)))
  }
  test("mistakes are found where they are") {
    assert(intercept[JsonException](parse("{\n  \"a\": 1,\n  oops\n}")).getMessage.contains("line 3"))
    Vector("", "[1,", "{\"a\"}", "tru", "\"abc", "1 2", "\"\\u12\"", "-").foreach(t => intercept[JsonException](parse(t)))
  }
  test("access") {
    val v = parse("""{"a":{"b":[1,2]},"s":"x"}""")
    assert(v("a")("b").ints == Vector(1, 2))
    assert(v("none")("of")("it").isNull)
    assert(v("none").intOr(4) == 4 && v("s").stringOr("y") == "x" && v.has("s") && !v.has("t"))
    assert(intercept[JsonException](v("s").int).getMessage.contains("number"))
  }
}
