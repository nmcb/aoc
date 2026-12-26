package aoc2017

import nmcb.*
import nmcb.predef.*

object Day23 extends AoC:

  /**
   * Part 1:
   *
   * You decide to head directly to the CPU and fix the printer from there.
   * As you get close, you find an experimental coprocessor doing so much work
   * that the local programs are afraid it will halt and catch fire. This
   * would cause serious issues for the rest of the computer, so you head in
   * and see what you can do.
   *
   * The code it's running seems to be a variant of the kind you saw recently
   * on that tablet. The general functionality seems very similar, but some of
   * the instructions are different:
   *
   * - set X Y sets register X to the value of Y.
   * - sub X Y decreases register X by the value of Y.
   * - mul X Y sets register X to the result of multiplying the value contained
   *   in register X by the value of Y.
   * - jnz X Y jumps with an offset of the value of Y, but only if the value of
   *   X is not zero. (An offset of 2 skips the next instruction, an offset of
   *   -1 jumps to the previous instruction, and so on.)
   *
   * Only the instructions listed above are used. The eight registers here,
   * named a through h, all start at 0.
   *
   * The coprocessor is currently set to some kind of debug mode, which allows
   * for testing, but prevents it from doing any meaningful work.
   *
   * If you run the program (your puzzle input), how many times is the mul
   * instruction invoked?
   */

  type Value = String | Long

  enum Inst:
    case SET(x: String, y: Value)
    case SUB(x: String, y: Value)
    case MUL(x: String, y: Value)
    case JNZ(x: Value, y: Value)

  import Inst.*

  val instructions: Vector[Inst] =
    def parseValue(s: String): Value = s.toLongOption.getOrElse(s)
    lines.collect:
      case s"set $x $y" => SET(x, parseValue(y))
      case s"sub $x $y" => SUB(x, parseValue(y))
      case s"mul $x $y" => MUL(x, parseValue(y))
      case s"jnz $x $y" => JNZ(parseValue(x), parseValue(y))

  case class CPU(prog: Vector[Inst], mem: Map[String, Long], pc: Int, countMUL: Long = 0):

    extension (v: Value)

      private def deref: Long =
        v match
          case l: Long   => l
          case r: String => mem(r)

    def running: Boolean =
      pc >= 0 && pc < prog.size

    def step: CPU =
      if running then
        prog(pc) match
          case SET(x, y) => copy(mem = mem.updated(x, y.deref), pc = pc + 1)
          case SUB(x, y) => copy(mem = mem.updated(x, x.deref - y.deref), pc = pc + 1)
          case MUL(x, y) => copy(mem = mem.updated(x, x.deref * y.deref), pc = pc + 1, countMUL = countMUL + 1)
          case JNZ(x, y) => copy(pc = if x.deref != 0 then pc + y.deref.toInt else pc + 1)
      else
        this

  object CPU:
    def load(prog: Vector[Inst]): CPU =
      CPU(prog = prog, mem = Map.empty.withDefaultValue(0L), pc = 0)

  def solve(prog: Vector[Inst]): Long =
    Iterator.iterate(CPU.load(prog))(_.step).findFirstNot(_.running).countMUL

  override lazy val answer1: Long = solve(instructions)

  /**
   * Part 2:
   *
   * Now, it's time to fix the problem.
   *
   * The debug mode switch is wired directly to register a. You flip the
   * switch, which makes register a now start at 1 when the program is
   * executed.
   *
   * Immediately, the coprocessor begins to overheat. Whoever wrote this
   * program obviously didn't choose a very efficient implementation. You'll
   * need to optimize the program if it has any hope of completing before
   * Santa needs that printer working.
   *
   * The coprocessor's ultimate goal is to determine the final value left in
   * register h once the program completes. Technically, if it had that...
   * it wouldn't even need to run the program.
   *
   * After setting register a to 1, if the program were to run to completion,
   * what value would be left in register h?
   */

  /*

  --Instructions

  set b 57
  set c b
  jnz a 2
  jnz 1 5
  mul b 100
  sub b -100000
  set c b
  sub c -17000
  set f 1
  set d 2
  set e 2
  set g d
  mul g e
  sub g b
  jnz g 2
  set f 0
  sub e -1
  set g e
  sub g b
  jnz g -8
  sub d -1
  set g d
  sub g b
  jnz g -13
  jnz f 2
  sub h -1
  set g b
  sub g c
  jnz g 2
  jnz 1 3
  sub b -17
  jnz 1 -23


  --Loop and if identification

  set b 57
  set c b

  jnz a 2
  jnz 1 5
  mul b 100
  sub b -100000
  set c b
  sub c -17000

    set f 1
    set d 2
      set e 2
        set g d
        mul g e
        sub g b

        jnz g 2
        set f 0

        sub e -1
        set g e
        sub g b
        jnz g -8
      sub d -1
      set g d
      sub g b
      jnz g -13

    jnz f 2
    sub h -1

    set g b
    sub g c

    jnz g 2
    jnz 1 3
    sub b -17
    jnz 1 -23


  --Higher level reengineering

  c = b = 57

  if a != 0:
    b = b * 100 + 100000
    c = b + 17000

  #b = 105700
  #c = 122700

    f = 1
    d = 2
      e = 2
        g = d * e - b

        if g == 0:
          f = 0


        e += 1
        g = e - b
        if g != 0: loop
      d += 1
      g = d - b
      if g != 0 loop

    if f == 0
      h += 1

    g = b - c
    if g == 0: break
    b += 17
    loop


  --Pseudo code reconstruction

  var h = 0

  for
    b <- 105700 to 122700 by 17
  do
    var f = 1

    for
      d <- 2 to b + 1
      e <- 2 to b + 1
    do
      if d * e == b then f = 0

    if f == 0 then h += 1


  --Prime recognition

  var h = 0

  for
    b <- 105700 to 122700 by 17
  do
    if !prime(b) h += 1

  */
  
  def notPrime(n: Int): Boolean =
    (2 to math.sqrt(n.toDouble).toInt).exists(n % _ == 0)

  override lazy val answer2: Int  = (105700 to 122700 by 17).count(notPrime)
