package aoc2016

import nmcb.*
import nmcb.predef.*

import scala.collection.mutable

object Day10 extends AoC:

  /**
   * Part 1:
   *
   * You come upon a factory in which many robots are zooming around handing
   * small microchips to each other.
   *
   * Upon closer examination, you notice that each bot only proceeds when it
   * has two microchips, and once it does, it gives each one to a different
   * bot or puts it in a marked "output" bin. Sometimes, bots take microchips
   * from "input" bins, too.
   *
   * Inspecting one of the microchips, it seems like they each contain a single
   * number; the bots must use some logic to decide what to do with each chip.
   * You access the local control computer and download the bots' instructions
   * (your puzzle input).
   *
   * Some of the instructions specify that a specific-valued microchip should
   * be given to a specific bot; the rest of the instructions indicate what a
   * given bot should do with its lower-value or higher-value chip.
   *
   * For example, consider the following instructions:
   *
   * value 5 goes to bot 2
   * bot 2 gives low to bot 1 and high to bot 0
   * value 3 goes to bot 1
   * bot 1 gives low to output 1 and high to bot 0
   * bot 0 gives low to output 2 and high to output 0
   * value 2 goes to bot 2
   *
   * - Initially, bot 1 starts with a value-3 chip, and bot 2 starts with a
   *   value-2 chip and a value-5 chip.
   * - Because bot 2 has two microchips, it gives its lower one (2) to bot 1
   *   and its higher one (5) to bot 0.
   * - Then, bot 1 has two microchips; it puts the value-2 chip in output 1
   *   and gives the value-3 chip to bot 0.
   * - Finally, bot 0 has two microchips; it puts the 3 in output 2 and the
   *   5 in output 0.
   *
   * In the end, output bin 0 contains a value-5 microchip, output bin 1
   * contains a value-2 microchip, and output bin 2 contains a value-3
   * microchip. In this configuration, bot number 2 is responsible for
   * comparing value-5 microchips with value-2 microchips.
   *
   * Based on your instructions, what is the number of the bot that is
   * responsible for comparing value-61 microchips with value-17 microchips?
   */

  enum Target(val index: Int) derives CanEqual:
    case Bot(override val index: Int) extends Target(index)
    case Out(override val index: Int) extends Target(index)

  import Target.*

  enum Inst:
    case Init(bot: Bot, value: Int)
    case Sort(bot: Bot, low: Target, high: Target)

  import Inst.*

  type TargetValues[A] = (Target, Set[A])

  extension [A](tvs: TargetValues[A])
    def target: Target = tvs._1
    def values: Set[A] = tvs._2

  type Result = (targets: Map[Target, Set[Int]], sorts: Map[Target, Set[Set[Int]]])

  private def solve(instructions: Vector[Inst]): Result =

    val targets: mutable.Map[Target, Set[Int]] =
      mutable.Map[Target, Set[Int]]().withDefaultValue(Set.empty)

    instructions.foreach:
      case Init(bot, value) => targets += bot -> (targets(bot) + value)
      case _                =>

    val sorts: mutable.Map[Target, Set[Set[Int]]] =
      mutable.Map[Target, Set[Set[Int]]]().withDefaultValue(Set.empty)

    var changed: Boolean = true

    while changed do
      changed = false
      targets.find(_.values.size == 2) match
        case Some((target, values)) =>
          instructions
            .find:
              case Sort(bot, _, _) => bot == target
              case _               => false
            match
              case Some(Sort(bot, low, high)) =>
                targets += low  -> (targets(low) + values.min)
                targets += high -> (targets(high) + values.max)
                targets += bot  -> Set.empty
                sorts   += bot  -> (sorts(bot) + values)
                changed = true
              case _ =>
        case None =>

    (targets = targets.toMap, sorts = sorts.toMap)

  private val ParseInit = """value (\d+) goes to bot (\d+)""".r
  private val ParseSort = """bot (\d+) gives low to (bot|output) (\d+) and high to (bot|output) (\d+)""".r

  def parseTarget(s: String, i: Int): Target =
    s match
      case "bot"    => Bot(i)
      case "output" => Out(i)

  def parse(s: String): Inst =
    s match
      case ParseInit(v, i)            => Init(Bot(i.toInt), v.toInt)
      case ParseSort(i, lt, l, ht, h) => Sort(Bot(i.toInt), parseTarget(lt, l.toInt), parseTarget(ht, h.toInt))

  val instructions: Vector[Inst] =
    input
      .linesIterator
      .map(parse)
      .toVector

  def solve1(instructions: Vector[Inst], values: Set[Int]): Int =
    solve(instructions)
      .sorts
      .findFirst(_.values.contains(values))
      .target
      .index

  override lazy val answer1: Int = solve1(instructions, Set(61, 17))

  /**
   * Part 2:
   *
   * What do you get if you multiply together the values of one chip in each
   * of outputs 0, 1, and 2?
   */

  def solve2(instructions: Vector[Inst]): Int =
    val result = solve(instructions)
    val out0 = result.targets(Out(0)).head
    val out1 = result.targets(Out(1)).head
    val out2 = result.targets(Out(2)).head
    out0 * out1 * out2

  override lazy val answer2: Int = solve2(instructions)
