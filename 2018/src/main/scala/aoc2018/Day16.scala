package aoc2018

import nmcb.*
import nmcb.predef.*

import scala.annotation.tailrec

object Day16 extends AoC:

  /**
   * Part 1:
   *
   * As you see the Elves defend their hot chocolate successfully, you go back
   * to falling through time. This is going to become a problem.
   *
   * If you're ever going to return to your own time, you need to understand
   * how this device on your wrist works. You have a little while before you
   * reach your next destination, and with a bit of trial and error, you manage
   * to pull up a programming manual on the device's tiny screen.
   *
   * According to the manual, the device has four registers (numbered 0 through
   * 3) that can be manipulated by instructions containing one of 16 opcodes.
   *    The registers start with the value 0.
   *
   * Every instruction consists of four values: an opcode, two inputs (named A
   * and B), and an output (named C), in that order. The opcode specifies the
   * behavior of the instruction and how the inputs are interpreted. The
   * output, C, is always treated as a register.
   *
   * In the opcode descriptions below, if something says "value A", it means to
   * take the number given as A literally. (This is also called an "immediate"
   * value.) If something says "register A", it means to use the number given
   * as A to read from (or write to) the register with that number. So, if the
   * opcode addi adds register A and value B, storing the result in register C,
   * and the instruction addi 0 7 3 is encountered, it would add 7 to the value
   * contained by register 0 and store the sum in register 3, never modifying
   * registers 0, 1, or 2 in the process.
   *
   * Many opcodes are similar except for how they interpret their arguments.
   * The opcodes fall into seven general categories:
   *
   * Addition:
   *
   * - addr (add register) stores into register C the result of adding register
   *   A and register B.
   * - addi (add immediate) stores into register C the result of adding
   *   register A and value B.
   *
   * Multiplication:
   *
   * - mulr (multiply register) stores into register C the result of
   *   multiplying register A and register B.
   * - muli (multiply immediate) stores into register C the result of
   *   multiplying register A and value B.
   *
   * Bitwise AND:
   *
   * - banr (bitwise AND register) stores into register C the result of the
   *   bitwise AND of register A and register B.
   * - bani (bitwise AND immediate) stores into register C the result of the
   *   bitwise AND of register A and value B.
   *
   * Bitwise OR:
   *
   * - borr (bitwise OR register) stores into register C the result of the
   *   bitwise OR of register A and register B.
   * - bori (bitwise OR immediate) stores into register C the result of the
   *   bitwise OR of register A and value B.
   *
   * Assignment:
   *
   * - setr (set register) copies the contents of register A into register C.
   *   (Input B is ignored.)
   * - seti (set immediate) stores value A into register C. (Input B is
   *   ignored.)
   *
   * Greater-than testing:
   *
   * - gtir (greater-than immediate/register) sets register C to 1 if value A
   *   is greater than register B. Otherwise, register C is set to 0.
   * - gtri (greater-than register/immediate) sets register C to 1 if register
   *   A is greater than value B. Otherwise, register C is set to 0.
   * - gtrr (greater-than register/register) sets register C to 1 if register
   *   A is greater than register B. Otherwise, register C is set to 0.
   *
   * Equality testing:
   *
   * - eqir (equal immediate/register) sets register C to 1 if value A is equal
   *   to register B. Otherwise, register C is set to 0.
   * - eqri (equal register/immediate) sets register C to 1 if register A is
   *   equal to value B. Otherwise, register C is set to 0.
   * - eqrr (equal register/register) sets register C to 1 if register A is equal
   *   to register B. Otherwise, register C is set to 0.
   *
   * Unfortunately, while the manual gives the name of each opcode, it doesn't
   * seem to indicate the number. However, you can monitor the CPU to see the
   * contents of the registers before and after instructions are executed to
   * try to work them out. Each opcode has a number from 0 through 15, but the
   * manual doesn't say which is which. For example, suppose you capture the
   * following sample:
   *
   * Before: [3, 2, 1, 1]
   * 9 2 1 2
   * After:  [3, 2, 2, 1]
   *
   * This sample shows the effect of the instruction 9 2 1 2 on the registers.
   * Before the instruction is executed, register 0 has value 3, register 1 has
   * value 2, and registers 2 and 3 have value 1. After the instruction is
   * executed, register 2's value becomes 2.
   *
   * The instruction itself, 9 2 1 2, means that opcode 9 was executed with
   * A=2, B=1, and C=2. Opcode 9 could be any of the 16 opcodes listed above,
   * but only three of them behave in a way that would cause the result shown
   * in the sample:
   *
   * - Opcode 9 could be mulr: register 2 (which has a value of 1) times
   *   register 1 (which has a value of 2) produces 2, which matches the value
   *   stored in the output register, register 2.
   * - Opcode 9 could be addi: register 2 (which has a value of 1) plus value
   *   1 produces 2, which matches the value stored in the output register,
   *   register 2.
   * - Opcode 9 could be seti: value 2 matches the value stored in the output
   *   register, register 2; the number given for B is irrelevant.
   *
   * None of the other opcodes produce the result captured in the sample.
   * Because of this, the sample above behaves like three opcodes.
   *
   * You collect many of these samples (the first section of your puzzle
   * input). The manual also includes a small test program (the second section
   * of your puzzle input) - you can ignore it for now.
   *
   * Ignoring the opcode numbers, how many samples in your puzzle input behave
   * like three or more opcodes?
   */

  type Codes = (Int, Int, Int, Int)

  extension (codes: Codes)
    def opcode: Int = codes._1
    def a: Int = codes._2
    def b: Int = codes._3
    def c: Int = codes._4

  type Mem   = Map[Int, Int]

  extension (mem: Mem)
    def valueOf(reg: Int)                                   : Int = mem.getOrElse(reg, 0)
    def setRI(a: Int, b: Int, c: Int, f: (Int, Int) => Int) : Mem = mem.updated(c, f(mem.valueOf(a), b))
    def setIR(a: Int, b: Int, c: Int, f: (Int, Int) => Int) : Mem = mem.updated(c, f(a, mem.valueOf(b)))
    def setRR(a: Int, b: Int, c: Int, f: (Int, Int) => Int) : Mem = mem.updated(c, f(mem.valueOf(a), mem.valueOf(b)))
    def setRN(a: Int, c: Int)                               : Mem = mem.updated(c, mem.valueOf(a))
    def setIN(a: Int, c: Int)                               : Mem = mem.updated(c, a)

  enum Inst derives CanEqual:
    case ADDR
    case ADDI
    case MULR
    case MULI
    case BANR
    case BANI
    case BORR
    case BORI
    case SETR
    case SETI
    case GTIR
    case GTRI
    case GTRR
    case EQIR
    case EQRI
    case EQRR

    def execute(codes: Codes)(mem: Mem): Mem =
      val (_, a, b, c) = codes
      this match
        case ADDR => mem.setRR(a, b, c, _ + _)
        case ADDI => mem.setRI(a, b, c, _ + _)
        case MULR => mem.setRR(a, b, c, _ * _)
        case MULI => mem.setRI(a, b, c, _ * _)
        case BANR => mem.setRR(a, b, c, _ & _)
        case BANI => mem.setRI(a, b, c, _ & _)
        case BORR => mem.setRR(a, b, c, _ | _)
        case BORI => mem.setRI(a, b, c, _ | _)
        case SETR => mem.setRN(a, c)
        case SETI => mem.setIN(a, c)
        case GTIR => mem.setIR(a, b, c, (a, b) => if a  > b then 1 else 0)
        case GTRI => mem.setRI(a, b, c, (a, b) => if a  > b then 1 else 0)
        case GTRR => mem.setRR(a, b, c, (a, b) => if a  > b then 1 else 0)
        case EQIR => mem.setIR(a, b, c, (a, b) => if a == b then 1 else 0)
        case EQRI => mem.setRI(a, b, c, (a, b) => if a == b then 1 else 0)
        case EQRR => mem.setRR(a, b, c, (a, b) => if a == b then 1 else 0)

  type Test  = (Mem, Codes, Mem)

  extension (test: Test)
    def before: Mem  = test._1
    def codes: Codes = test._2
    def after: Mem   = test._3

  val (tests: Vector[Test], program: Vector[Codes]) =
    val Array(prefix, postfix) = input.split("\n\n\n")

    val tests =
      prefix
        .linesIterator
        .filterNot(_.isBlank)
        .grouped(3)
        .map: lines =>
          val Seq(l1, l2, l3) = lines
          val before = l1 match
            case s"Before: [$r0, $r1, $r2, $r3]" =>
              Map(0 -> r0.toInt, 1 -> r1.toInt, 2 -> r2.toInt, 3 -> r3.toInt)
          val instruction = l2 match
            case s"$op $a $b $c" =>
              (op.toInt, a.toInt, b.toInt, c.toInt)
          val after = l3 match
            case s"After:  [$r0, $r1, $r2, $r3]" =>
              Map(0 -> r0.toInt, 1 -> r1.toInt, 2 -> r2.toInt, 3 -> r3.toInt)
          (before, instruction, after)
        .toVector

    val codes =
      postfix
        .linesIterator
        .filterNot(_.isBlank)
        .map:
          case s"$op $a $b $c" =>
            (op.toInt, a.toInt, b.toInt, c.toInt)
        .toVector

    (tests, codes)

  def comply(test: Test): Set[Inst] =
    val (before, codes, after) = test
    Inst.values.filter(_.execute(codes)(before) == after).toSet

  override lazy val answer1: Int = tests.map(comply).count(_.size >= 3)

  /**
   * Part 2:
   *
   * Using the samples you collected, work out the number of each opcode and
   * execute the test program (the second section of your puzzle input).
   *
   * What value is contained in register 0 after executing the test program?
   */

  def reengineer(tests: Vector[Test]): Map[Int, Inst] =

    @tailrec
    def loop(todo: Map[Int, Set[Inst]], found: Map[Int, Inst] = Map.empty): Map[Int, Inst] =

      type Todo = (Int, Set[Inst])

      extension (todo: Todo)
        def opcode: Int           = todo.left
        def candidates: Set[Inst] = todo.right
        def instruction: Inst     = candidates.head

      todo.find(_.candidates.size == 1) match
        case None =>
          found
        case Some(result) =>
          val next    = todo.view.mapValues(_ - result.instruction).toMap - result.opcode
          val updated = found + (result.opcode -> result.instruction)
          loop(todo = next, found = updated)

    loop(tests.groupMapReduce(_.codes.opcode)(comply)(_ union _))


  def solve2(tests: Vector[Test], program: Vector[Codes]): Int =
    val instructionOf: Map[Int, Inst] = reengineer(tests)
    program.foldLeft(Map.empty[Int, Int])((mem, codes) => instructionOf(codes.opcode).execute(codes)(mem))(0)

  override lazy val answer2: Int = solve2(tests, program)
