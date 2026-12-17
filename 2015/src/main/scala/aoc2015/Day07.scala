package aoc2015

import nmcb.*

import scala.annotation.*

object Day07 extends AoC:

  /**
   * Part 1:
   *
   * This year, Santa brought little Bobby Tables a set of wires and bitwise
   * logic gates! Unfortunately, little Bobby is a little under the recommended
   * age range, and he needs help assembling the circuit.
   *
   * Each wire has an identifier (some lowercase letters) and can carry a 16-bit
   * signal (a number from 0 to 65535). A signal is provided to each wire by a
   * gate, another wire, or some specific value. Each wire can only get a signal
   * from one source, but can provide its signal to multiple destinations.
   *
   * A gate provides no signal until all of its inputs have a signal.
   *
   * The included instructions booklet describes how to connect the parts
   * together: x AND y -> z means to connect wires x and y to an AND gate, and
   * then connect its output to wire z.
   *
   * For example:
   *
   * - 123 -> x means that the signal 123 is provided to wire x.
   * - x AND y -> z means that the bitwise AND of wire x and wire y is provided
   *   to wire z.
   * - p LSHIFT 2 -> q means that the value from wire p is left-shifted by 2 and
   *   then provided to wire q.
   * - NOT e -> f means that the bitwise complement of the value from wire e is
   *   provided to wire f.
   *
   * Other possible gates include OR (bitwise OR) and RSHIFT (right-shift). If,
   * for some reason, you'd like to emulate the circuit instead, almost all
   * programming languages (for example, C, JavaScript, or Python) provide
   * operators for these gates.
   *
   * For example, here is a simple circuit:
   *
   * 123 -> x
   * 456 -> y
   * x AND y -> d
   * x OR y -> e
   * x LSHIFT 2 -> f
   * y RSHIFT 2 -> g
   * NOT x -> h
   * NOT y -> i
   *
   * After it is run, these are the signals on the wires:
   *
   * d: 72
   * e: 507
   * f: 492
   * g: 114
   * h: 65412
   * i: 65079
   * x: 123
   * y: 456
   *
   * In little Bobby's kit's instructions booklet (provided as your puzzle
   * input), what signal is ultimately provided to wire a?
   */

  type Wire = String
  type Env  = Map[Wire, Int]

  sealed trait Rule:
    def ret: Wire
    def call(env: Env): Option[Int]

  case class Op(op: Int => Int, ret: Wire, arg: Wire) extends Rule:
    def call(env: Env): Option[Int] =
      env.get(arg).map(op)

  case class BinOp(op: Int => Int => Int, ret: Wire, lhs: Wire, rhs: Wire) extends Rule:
    def call(env: Env): Option[Int] =
      env.get(lhs).flatMap(lv => env.get(rhs).map(rv => op(lv)(rv)))

  case class Val(value: Int, ret: Wire, args: Vector[Wire] = Vector.empty) extends Rule:
    def call(env: Env): Option[Int] =
      Some(value)

  object Rule:

    def fromString(s: String): Rule =
      s match
        case s"$lhs AND $rhs -> $ret" if lhs.toIntOption.isDefined  =>
          Op(rv => lhs.toInt & rv, ret, rhs)
        case s"$lhs AND $rhs -> $ret" =>
          BinOp(lv => rv => lv & rv, ret, lhs, rhs)
        case s"$lhs OR $rhs -> $ret" =>
          BinOp(lv => rv => lv | rv, ret, lhs, rhs)
        case s"$lhs RSHIFT $rhs -> $ret" if rhs.toIntOption.isDefined =>
          Op(lv => lv >> rhs.toInt, ret, lhs)
        case s"$lhs RSHIFT $rhs -> $ret" =>
          BinOp(lv => rv => lv >> rv, ret, lhs, rhs)
        case s"$lhs LSHIFT $rhs -> $ret" if rhs.toIntOption.isDefined =>
          Op(lv => lv << rhs.toInt, ret, lhs)
        case s"$lhs LSHIFT $rhs -> $ret" =>
          BinOp(lv => rv => lv << rv, ret, lhs, rhs)
        case s"NOT $rhs -> $ret" =>
          Op(rv => ~rv & 0x0000FFFF, ret, rhs)
        case s"$arg -> $ret" if arg.toIntOption.isDefined =>
          Val(arg.toInt, ret)
        case s"$rhs -> $ret" =>
          Op(identity, ret, rhs)


  def solve(rules: Vector[Rule], wire: Wire): Int =
    @tailrec
    def fold(rules: Seq[Rule], env: Env = Map.empty): Int =
      env.get(wire).runtimeChecked match
        case Some(v) => v
        case None    => rules match
          case rule +: rest => rule.call(env) match
            case Some(v)    => fold(rest, env.updated(rule.ret, v))
            case None       => fold(rest :+ rule, env)
    fold(rules)

  val rules: Vector[Rule] = lines.map(Rule.fromString)
  
  override lazy val answer1: Int = solve(rules = rules, wire = "a")

  /**
   * Part 2:
   *
   * Now, take the signal you got on wire a, override wire b to that signal,
   * and reset the other wires (including wire a). What new signal is ultimately
   * provided to wire a?
   */

  lazy val overridden: Vector[Rule] = Val(answer1, "b") +: rules.filterNot(_.ret == "b")

  override lazy val answer2: Int = solve(rules = overridden, wire = "a")
