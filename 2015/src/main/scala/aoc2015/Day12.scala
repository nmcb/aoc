package aoc2015

import nmcb.*
import nmcb.parsing.*

import scala.annotation.tailrec

object Day12 extends AoC:

  /**
   * Part 1:
   *
   * Santa's Accounting-Elves need help balancing the books after a recent order.
   * Unfortunately, their accounting software uses a peculiar storage format.
   * That's where you come in.
   *
   * They have a JSON document which contains a variety of things: arrays
   * ([1,2,3]), objects ({"a":1, "b":2}), numbers, and strings. Your first job is
   * to simply find all of the numbers throughout the document and add them
   * together.
   *
   * For example:
   *
   * - [1,2,3] and {"a":2,"b":4} both have a sum of 6.
   * - [[[3]]] and {"a":{"b":4},"c":-1} both have a sum of 3.
   * - {"a":[-1,1]} and [-1,{"a":1}] both have a sum of 0.
   * - [] and {} both have a sum of 0.
   *
   * You will not encounter any strings containing numbers.
   *
   * What is the sum of all numbers in the document?
   */

  object Json:

    def string: P[String] =
      for _ <- char('"') ; s <- satisfy(_.isLetter).zeroOrMore ; _ <- char('"') yield s.mkString

    def number: P[Long] =
      (for _ <- char('-') ; i <- digits yield -i) | digits

    def member: P[(String, Json)] =
      for k <- string ; _ <- char(':') ; v <- json yield (k,v)

    def obj: P[Json] =
      for _ <- char('{') ; ms <- separated(',', member) ; _ <- char('}') yield Obj(ms.toMap)

    def arr: P[Json] =
      for _ <- char('[') ; es <- separated(',', json) ; _ <- char(']') yield Arr(es.toVector)

    def num: P[Json] =
      number.map(i => Num(i))

    def str: P[Json] =
      string.map(s => Str(s))

    def json: P[Json] =
      arr | obj | num | str

    def parse(s: String): Json =
      json.run(s)

  enum Json derives CanEqual:
    case Str(underlying: String)             extends Json
    case Num(underlying: Long)               extends Json
    case Arr(underlying: Vector[Json])       extends Json
    case Obj(underlying: Map[String,Json])   extends Json
  
  import Json.*

  def solve(json: Json, objValueFilter: Json => Boolean = _ => true): Long =
    @tailrec
    def loop(stack: Vector[Json], count: Long): Long =
      stack.runtimeChecked match
        case Vector() =>
          count
        case json +: rest =>
          json match
            case Str(_) =>
              loop(rest, count)
            case Num(n) =>
              loop(rest, count + n)
            case Arr(js) =>
              loop(js :++ rest, count)
            case Obj(ms) =>
              if ms.values.forall(objValueFilter) then
                loop(ms.values.toVector :++ rest, count)
              else loop(rest, count)

    loop(stack = Vector(json), count = 0)

  lazy val puzzle: Json = Json.parse(input)

  override lazy val answer1: Long = solve(puzzle)

  /**
   * Part 2:
   *
   * Uh oh - the Accounting-Elves have realized that they double-counted
   * everything red.
   *
   * Ignore any object (and all of its children) which has any property
   * with the value "red". Do this only for objects ({...}), not arrays
   * ([...]).
   *
   * - [1,2,3] still has a sum of 6.
   * - [1,{"c":"red","b":2},3] now has a sum of 4, because the middle
   *   object is ignored.
   * - {"d":"red","e":[1,2,3,4],"f":5} now has a sum of 0, because the
   *   entire structure is ignored.
   * - [1,"red",5] has a sum of 6, because "red" in an array has no
   *   effect.
   */

  override lazy val answer2: Long = solve(puzzle, _ != Str("red"))
