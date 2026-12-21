package aoc2015

import nmcb.*
import scala.annotation.tailrec

object Day23 extends AoC:

  /**
   * Part 1:
   *
   * Little Jane Marie just got her very first computer for Christmas from some
   * unknown benefactor. It comes with instructions and an example program, but
   * the computer itself seems to be malfunctioning. She's curious what the
   * program does, and would like you to help her run it.
   *
   * The manual explains that the computer supports two registers and six
   * instructions (truly, it goes on to remind the reader, a state-of-the-art
   * technology). The registers are named a and b, can hold any non-negative
   * integer, and begin with a value of 0. The instructions are as follows:
   *
   * - hlf r sets register r to half its current value, then continues with the
   *   next instruction.
   * - tpl r sets register r to triple its current value, then continues with
   *   the next instruction.
   * - inc r increments register r, adding 1 to it, then continues with the next
   *   instruction.
   * - jmp offset is a jump; it continues with the instruction offset away
   *   relative to itself.
   * - jie r, offset is like jmp, but only jumps if register r is even ("jump
   *   if even").
   * - jio r, offset is like jmp, but only jumps if register r is 1 ("jump if
   *   one", not odd).
   *
   * All three jump instructions work with an offset relative to that
   * instruction. The offset is always written with a prefix + or - to indicate
   * the direction of the jump (forward or backward, respectively). For
   * example, jmp +1 would simply continue with the next instruction, while
   * jmp +0 would continuously jump back to itself forever.
   *
   * The program exits when it tries to run an instruction beyond the ones
   * defined.
   *
   * For example, this program sets a to 2, because the jio instruction causes
   * it to skip the tpl instruction:
   *
   * - inc a
   * - jio a, +2
   * - tpl a
   * - inc a
   * -
   * What is the value in register b when the program in your puzzle input is
   * finished executing?
   */

  type Register  = String
  type Registers = Map[Register, Int]

  extension (registers: Registers)

    def valueOf(r: Register): Int =
      registers(r)

    def update(r: Register, f: Int => Int): Registers =
      registers.updated(r, f(valueOf(r)))

    def even(r: Register): Boolean =
      valueOf(r) % 2 == 0

    def isOne(r: Register): Boolean =
      valueOf(r) == 1


  enum Inst:
    case HLF(r: Register)
    case TPL(r: Register)
    case INC(r: Register)
    case JMP(offset: Int)
    case JIE(r: Register, offset: Int)
    case JIO(r: Register, offset: Int)

  import Inst.*

  val instructions: Vector[Inst] =
    lines.collect:
      case s"hlf $r"     => HLF(r)
      case s"tpl $r"     => TPL(r)
      case s"inc $r"     => INC(r)
      case s"jmp $o"     => JMP(o.toInt)
      case s"jie $r, $o" => JIE(r, o.toInt)
      case s"jio $r, $o" => JIO(r, o.toInt)

  case class CPU(program: Vector[Inst], pc: Int = 0, registers: Registers = Map.empty.withDefaultValue(0)):

    def terminated: Boolean =
      pc < 0 || pc >= program.length

    def step: CPU =
      program(pc) match
        case HLF(r)    => copy(pc = pc + 1, registers = registers.update(r, _ / 2))
        case TPL(r)    => copy(pc = pc + 1, registers = registers.update(r, _ * 3))
        case INC(r)    => copy(pc = pc + 1, registers = registers.update(r, _ + 1))
        case JMP(o)    => copy(pc = pc + o)
        case JIE(r, o) => if registers.even(r)  then copy(pc = pc + o) else copy(pc = pc + 1)
        case JIO(r, o) => if registers.isOne(r) then copy(pc = pc + o) else copy(pc = pc + 1)

    @tailrec
    final def run: CPU =
      if terminated then this else step.run

    def valueOfRegister(register: Register): Int =
      registers.valueOf(register)

    def withRegister(register: Register, value: Int): CPU =
      copy(registers = registers.updated(register, value))

  override lazy val answer1: Int = CPU(instructions).run.valueOfRegister("b")

  /**
   * Part 2:
   *
   * The unknown benefactor is very thankful for releasi-- er, helping little
   * Jane Marie with her computer. Definitely not to distract you, what is the
   * value in register b after the program is finished executing if register a
   * starts as 1 instead?
   */

  override lazy val answer2: Int = CPU(instructions).withRegister("a", 1).run.valueOfRegister("b")
