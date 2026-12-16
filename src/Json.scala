// SPDX-License-Identifier: GPL-3.0-or-later
package ytdlpgui

/** A small JSON reader for yt-dlp's `-J` output. Only what the app reads is modelled: no writer, no streaming. */
enum Json:
  case Obj(fields: Map[String, Json])
  case Arr(items: Vector[Json])
  case Str(value: String)
  case Num(value: Double)
  case Bool(value: Boolean)
  case Null

  def apply(key: String): Json = this match
    case Obj(f) => f.getOrElse(key, Null)
    case _ => Null

  def str: Option[String] = this match
    case Str(s) => Some(s)
    case Num(n) => Some(if n == n.floor && math.abs(n) < 1e15 then n.toLong.toString else n.toString)
    case _ => None

  def num: Option[Double] = this match
    case Num(n) => Some(n)
    case _ => None

  def arr: Vector[Json] = this match
    case Arr(items) => items
    case _ => Vector.empty

  def bool: Option[Boolean] = this match
    case Bool(b) => Some(b)
    case _ => None

object Json:
  final class ParseException(msg: String) extends Exception(msg)

  def parse(text: String): Json =
    val p = new Parser(text)
    p.skipWs()
    val v = p.value()
    p.skipWs()
    if p.pos != text.length then throw new ParseException(s"trailing data at ${p.pos}")
    v

  private final class Parser(s: String):
    var pos = 0

    def fail(what: String) = throw new ParseException(s"$what at $pos")

    def skipWs(): Unit =
      while pos < s.length && (s.charAt(pos) match { case ' ' | '\n' | '\r' | '\t' => true; case _ => false }) do pos += 1

    def expect(c: Char): Unit =
      if pos >= s.length || s.charAt(pos) != c then fail(s"expected '$c'")
      pos += 1

    def value(): Json =
      if pos >= s.length then fail("unexpected end")
      s.charAt(pos) match
        case '{' => obj()
        case '[' => arr()
        case '"' => Json.Str(string())
        case 't' => literal("true", Json.Bool(true))
        case 'f' => literal("false", Json.Bool(false))
        case 'n' => literal("null", Json.Null)
        case 'N' => literal("NaN", Json.Num(Double.NaN)) // Python's json module writes these
        case 'I' => literal("Infinity", Json.Num(Double.PositiveInfinity))
        case _ => number()

    def literal(word: String, v: Json): Json =
      if !s.startsWith(word, pos) then fail("bad literal")
      pos += word.length
      v

    def obj(): Json =
      expect('{')
      val b = Map.newBuilder[String, Json]
      skipWs()
      if pos < s.length && s.charAt(pos) == '}' then { pos += 1; return Json.Obj(Map.empty) }
      var more = true
      while more do
        skipWs()
        val k = string()
        skipWs(); expect(':'); skipWs()
        b += k -> value()
        skipWs()
        if pos < s.length && s.charAt(pos) == ',' then pos += 1 else { expect('}'); more = false }
      Json.Obj(b.result())

    def arr(): Json =
      expect('[')
      val b = Vector.newBuilder[Json]
      skipWs()
      if pos < s.length && s.charAt(pos) == ']' then { pos += 1; return Json.Arr(Vector.empty) }
      var more = true
      while more do
        skipWs()
        b += value()
        skipWs()
        if pos < s.length && s.charAt(pos) == ',' then pos += 1 else { expect(']'); more = false }
      Json.Arr(b.result())

    def string(): String =
      expect('"')
      val sb = new StringBuilder
      var done = false
      while !done do
        if pos >= s.length then fail("unterminated string")
        val c = s.charAt(pos)
        pos += 1
        c match
          case '"' => done = true
          case '\\' =>
            if pos >= s.length then fail("bad escape")
            val e = s.charAt(pos)
            pos += 1
            e match
              case 'n' => sb += '\n'
              case 't' => sb += '\t'
              case 'r' => sb += '\r'
              case 'b' => sb += '\b'
              case 'f' => sb += '\f'
              case 'u' =>
                if pos + 4 > s.length then fail("bad unicode escape")
                sb += Integer.parseInt(s.substring(pos, pos + 4), 16).toChar
                pos += 4
              case other => sb += other
          case other => sb += other
      sb.toString

    def number(): Json =
      val start = pos
      if pos < s.length && s.charAt(pos) == '-' then
        pos += 1
        if s.startsWith("Infinity", pos) then { pos += 8; return Json.Num(Double.NegativeInfinity) }
      while pos < s.length && (s.charAt(pos) match { case c if c.isDigit => true; case '.' | 'e' | 'E' | '+' | '-' => true; case _ => false }) do pos += 1
      if start == pos then fail("unexpected character")
      try Json.Num(s.substring(start, pos).toDouble)
      catch case _: NumberFormatException => fail("bad number")
