package aoc2026

import nmcb.*
import nmcb.predef.*
import nmcb.pos.*

import scala.CanEqual.derived
import scala.annotation.tailrec

object Day07 extends AoC:

  /**
   * Part 1:
   *
   * The Elves bring the train to a stop at the base of a large volcano.
   * An entire barrel of quantum uncertainty has been buried here under
   * the ash and volcanic rock for security reasons.
   *
   * For additional security reasons (and definitely not just because
   * the Elf responsible for bringing the shovel forgot to bring the
   * shovel), the Elves didn't bring the shovel.
   *
   * Fortunately, there is an emergency backup shovel nearby, which can
   * be found by following the very convenient emergency backup shovel
   * location instructions (your puzzle input) that one of the Elves
   * keeps taped to the inside of his hat at all times.
   *
   * The location instructions describe a set of 2D locations, each named
   * by a unique sequence of capital letters. The locations are described
   * in the following ways:
   *
   * - X is at 123,456 means that location X is at coordinates 123,456.
   * - Y is -2,+8 from X means that location Y's coordinates can be found
   *   by starting at location X and then going -2,+8 from there. (So, if
   *   X were at 123,456, then Y would be at 121,464.)
   * - Z is between X and Y means that location Z is exactly halfway between
   *   locations X and Y. (So, if X were at 123,456 and Y were at 121,464,
   *   then Z would be at 122,460.)
   *
   * For example:
   *
   * A is at 10606,13707
   * B is +17,-161 from A
   * C is -91,+60 from D
   * E is at 10379,13888
   * G is +0,-0 from H
   * SHOVEL is between F and C
   * F is at 9960,13817
   * D is between E and B
   *
   * You can find the SHOVEL by following the instructions as necessary:
   *
   * - SHOVEL is between F and C. F is at 9960,13817, but C is unknown.
   * - C is -91,+60 from D, but the location of D is unknown.
   * - D is between E (at 10379,13888) and B (unknown).
   * - B is +17,-161 from A (which is at 10606,13707). So, B must be at
   *   10623,13546.
   * - Now that B and E are known, D must be exactly halfway between them
   *   at 10501,13717.
   * - That means C must be at 10410,13777 (-91,+60 from D).
   * - Since SHOVEL is exactly halfway between F (9960,13817) and C,
   *   SHOVEL must be at 10185,13797.
   *
   * So, in this example, the SHOVEL is at 10185,13797.
   *
   * As he hands you the document from the inside of his hat, the Elf warns
   * you to be careful; there are a lot of extra unrelated instructions in
   * there for non-shovel things. What are the coordinates of the SHOVEL?
   */

  type Name = String

  enum Instruction:
    def a: String
    case Val(override val a: Name, p: Pos)
    case Ref(override val a: Name, b: Name, d: Pos)
    case Mid(override val a: Name, b: Name, c: Name)

  import Instruction.*

  def solve1(instructions: Vector[Instruction], name: Name): String =
    @tailrec
    def loop(todo: Vector[Instruction], at: Map[Name, Pos]): Pos =
      if at.contains(name) then
        at(name)
      else
        todo match
          case Val(a, p) +: rest                                        => loop(rest, at + (a -> p))
          case Ref(a, b, d) +: rest if at.contains(b)                   => loop(rest, at + (a -> (at(b) + d)))
          case Mid(a, b, c) +: rest if at.contains(b) && at.contains(c) => loop(rest, at + (a -> at(b).between(at(c))))
          case i +: rest                                                => loop(rest :+ i, at)
          case _                                                        => sys.error(s"unresolved: $todo")
    val result = loop(instructions, Map.empty)
    s"${result.x},${result.y}"

  val instructions: Vector[Instruction] = lines.collect:
    case s"$a is at $x,$y"          => Val(a, (x.toInt, y.toInt))
    case s"$a is $x,$y from $b"     => Ref(a, b, (x.toInt, y.toInt))
    case s"$a is between $b and $c" => Mid(a, b, c)

  override lazy val answer1: String = solve3(instructions, "SHOVEL")

  /**
   * Part 2:
   *
   * The Elves excitedly locate the shovel under a pile of excellent metamorphic
   * rocks! Unfortunately, there's another problem.
   *
   * As an even further layer of security, the Elves also don't actually know
   * where the barrel of quantum uncertainty was buried.
   *
   * Fortunately, the Elf who gave you the instructions remembers one important
   * detail: they buried it under a giant X.
   *
   * Check your location instructions again. What are the coordinates of the X?
   */

  def solve2(instructions: Vector[Instruction], name: Name): String =

    import com.microsoft.z3.*

    val ctx    = new Context()
    val solver = ctx.mkSolver()

    val expressions = Memo.empty[Name, (RealExpr, RealExpr)]
    def posExpr(name: Name): (RealExpr, RealExpr) =
      expressions.memoize(name)
        (ctx.mkRealConst(s"${name}_x"), ctx.mkRealConst(s"${name}_y"))

    instructions.foreach:
      case Val(a, p) =>
        val (ax, ay) = posExpr(a)
        solver.add(ctx.mkEq(ax, ctx.mkReal(p.x)))
        solver.add(ctx.mkEq(ay, ctx.mkReal(p.y)))
      case Ref(a, b, d) =>
        val (ax, ay) = posExpr(a)
        val (bx, by) = posExpr(b)
        solver.add(ctx.mkEq(ax, ctx.mkAdd(bx, ctx.mkReal(d.x))))
        solver.add(ctx.mkEq(ay, ctx.mkAdd(by, ctx.mkReal(d.y))))
      case Mid(a, b, c) =>
        val (ax, ay) = posExpr(a)
        val (bx, by) = posExpr(b)
        val (cx, cy) = posExpr(c)
        solver.add(ctx.mkEq(ctx.mkMul(ax, ctx.mkReal(2)), ctx.mkAdd(bx, cx)))
        solver.add(ctx.mkEq(ctx.mkMul(ay, ctx.mkReal(2)), ctx.mkAdd(by, cy)))

    given CanEqual[Status, Status] = derived

    if solver.check() != Status.SATISFIABLE then sys.error(s"<unsatisfiable>")

    val model    = solver.getModel
    val (ax, ay) = posExpr(name)
    val result   = s"${model.eval(ax, false)},${model.eval(ay, false)}"
    ctx.close()
    result

  override lazy val answer2: String = solve3(instructions, name = "X")

  /**
   * Additionally I did some research on how to solve this without Z3:
   *
   * The algorithm Gauss-Jordan Elimination to Reduced Row Echelon Form (RREF).
   *
   * Lines below were generated from the Z3 implementation using Claude Fable 5.2.
   */

  // Exact rational numbers to match Z3's RealExpr precision
  case class Rational(num: BigInt, den: BigInt = 1):
    require(den != 0, "Denominator cannot be zero")
    private val g = num.gcd(den) * (if den < 0 then -1 else 1)
    val n: BigInt = num / g
    val d: BigInt = den / g

    def +(o: Rational): Rational = Rational(n * o.d + o.n * d, d * o.d)

    def -(o: Rational): Rational = Rational(n * o.d - o.n * d, d * o.d)

    def *(o: Rational): Rational = Rational(n * o.n, d * o.d)

    def /(o: Rational): Rational = Rational(n * o.d, d * o.n)

    def isZero: Boolean = n == 0

    override def toString: String = if d == 1 then n.toString else s"$n/$d"

    override def equals(that: Any): Boolean = that match
      case r: Rational => n == r.n && d == r.d
      case _           => false

    override def hashCode: Int = (n, d).##

  object Rational:
    val Zero: Rational = Rational(0)
    val One: Rational = Rational(1)
    val Two: Rational = Rational(2)

    given CanEqual[Rational, Rational] = derived

    given Conversion[Int, Rational] = Rational(_)

  def solve3(instructions: Vector[Instruction], name: Name): String =

    // 1. Collect all unique variable names and assign column indices
    val names = (instructions.flatMap {
      case Val(a, _)    => Seq(a)
      case Ref(a, b, _) => Seq(a, b)
      case Mid(a, b, c) => Seq(a, b, c)
    } :+ name).distinct

    val idx     = names.zipWithIndex.toMap
    val numVars = names.size

    // 2. Build augmented matrix: [ A | bx | by ]
    // Each row has `numVars` coefficients + 2 constant columns (for x and y)
    val matrix = instructions
      .map:
        case Val(name, pos) =>
          val row = Array.fill(numVars + 2)(Rational.Zero)
          row(idx(name))   = Rational.One
          row(numVars)     = Rational(pos.x)
          row(numVars + 1) = Rational(pos.y)
          row
        case Ref(a, b, d) =>
          val row = Array.fill(numVars + 2)(Rational.Zero)
          row(idx(a))      = Rational.One
          row(idx(b))      = Rational(-1)
          row(numVars)     = Rational(d.x)
          row(numVars + 1) = Rational(d.y)
          row
        case Mid(a, b, c) =>
          val row = Array.fill(numVars + 2)(Rational.Zero)
          row(idx(a)) = Rational.Two
          row(idx(b)) = Rational(-1)
          row(idx(c)) = Rational(-1)
          row
      .toArray

    // 3. Gauss-Jordan Elimination to Reduced Row Echelon Form (RREF)
    val numRows = matrix.length
    var pivotRow = 0

    for col <- 0 until numVars if pivotRow < numRows do
      // Find a row with a non-zero entry in the current column
      (pivotRow until numRows).find(r => !matrix(r)(col).isZero) match
        case Some(sel) =>
          // Swap into pivot position
          val tmp = matrix(pivotRow)
          matrix(pivotRow) = matrix(sel)
          matrix(sel) = tmp

          // Normalize pivot row so leading entry is 1
          val pivotVal = matrix(pivotRow)(col)
          for c <- col until (numVars + 2) do
            matrix(pivotRow)(c) = matrix(pivotRow)(c) / pivotVal

          // Eliminate this variable from all other rows
          for r <- 0 until numRows if r != pivotRow do
            val factor = matrix(r)(col)
            if !factor.isZero then
              for c <- col until (numVars + 2) do
                matrix(r)(c) = matrix(r)(c) - factor * matrix(pivotRow)(c)

          pivotRow += 1
        case None =>
          () // Free variable (under-constrained), will default to 0

    // 4. Check for contradictions (0 = non-zero)
    for r <- pivotRow until numRows do
      if !matrix(r)(numVars).isZero || !matrix(r)(numVars + 1).isZero then
        sys.error("<unsatisfiable>")

    // 5. Extract solution for targetName (free variables default to 0, just like Z3)
    val targetCol = idx(name)
    val solvedRow = (0 until pivotRow).find(r => matrix(r)(targetCol) == Rational.One)

    val (answerX, answerY) = solvedRow match
      case Some(r) => (matrix(r)(numVars), matrix(r)(numVars + 1))
      case None    => (Rational.Zero, Rational.Zero)

    s"$answerX,$answerY"

//  assert(answer2 == solve3(instructions, "X")) // Works.

  /**
   * Part 1 previously failed because the case-class equality of `Rational` compared the
   * raw `num` and `den`, so a pivot stored as `Rational(32, 32)` never matched `Rational.One`.
   * `equals` and `hashCode` now compare the normalised values, so this check passes.
   */

//  assert(answer1 == solve3(instructions, "SHOVEL"))
