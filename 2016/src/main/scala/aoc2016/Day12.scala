package aoc2016

import nmcb.*
import scala.annotation.tailrec
import scala.util.Try

object Day12 extends AoC:

  type Value     = Int
  type Register  = String
  type Operand   = Value | Register
  type Registers = Map[Register, Value]

  enum Instruction:
    case CPY(operand: Operand, register: Register)
    case INC(register: Register)
    case DEC(register: Register)
    case JNZ(operand: Operand, offset: Value)

  object Instruction:

    extension (s: String)
      def toValue: Value       = s.toInt
      def toRegister: Register = s
      def toOperand: Operand   = Try(s.toValue).getOrElse(s)


    def fromString(s: String): Instruction =
      s match
        case s"cpy $x $y" => CPY(x.toOperand, y.toRegister)
        case s"inc $x"    => INC(x.toRegister)
        case s"dec $x"    => DEC(x.toRegister)
        case s"jnz $x $y" => JNZ(x.toOperand, y.toValue)


  case class CPU(instructions: Vector[Instruction], pc: Int = 0, registers: Registers = Map.empty):

    import Instruction.*

    private def halted: Boolean =
      pc >= instructions.size

    def valueOf(operand: Operand): Value =
      operand match
        case r: Register => registers.getOrElse(r, 0)
        case i: Value    => i

    private def update(register: Register, operand: Operand, f: Value => Value = identity): CPU =
      val value = (f compose valueOf)(operand)
      copy(registers = registers.updated(register, value))

    @tailrec
    final def run: CPU =
      if halted then
        this
      else
        instructions(pc) match
          case CPY(o, r)                    => copy(pc = pc + 1).update(r, o).run
          case INC(r)                       => copy(pc = pc + 1).update(r, r, _ + 1).run
          case DEC(r)                       => copy(pc = pc + 1).update(r, r, _ - 1).run
          case JNZ(o, v) if valueOf(o) != 0 => copy(pc = pc + v).run
          case _                            => copy(pc = pc + 1).run

  val instructions: Vector[Instruction] = lines.map(Instruction.fromString)

  val init: Registers = Map("c" -> 1)

  override lazy val answer1: Value = CPU(instructions = instructions).run.valueOf("a")
  override lazy val answer2: Value = CPU(instructions = instructions, registers = init).run.valueOf("a")
