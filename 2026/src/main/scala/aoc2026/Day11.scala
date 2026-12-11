package aoc2026

import nmcb.*
import nmcb.predef.*

import scala.Option.when

object Day11 extends AoC:

  /**
   * Part 1:
   *
   * The Elves bring the train to a stop at a massive storage facility that
   * seems to go on forever. Due to its proximity to the North Pole complex,
   * a vast array of useful things have been staged here. Today, the Elves
   * just need to grab the official North Pole hard copy of pi.
   *
   * You all make your way inside and find the on-duty warehouse manager. He
   * explains that the bad weather recently caused a nearby tree to fall and
   * take out the power lines for the facility. Although they managed to repair
   * the power lines, the brief power outage had given one of the Elves an
   * opportunity to take a walk, during which she found a particularly cool
   * rock. When she brought the rock back, another Elf got a little too excited
   * about it, startling yet another Elf across the warehouse, who spilled his
   * coffee on the only computer old enough to run the warehouse logistics
   * software that tracks where items are located.
   *
   * They do have a backup copy of the warehouse logistics software (your puzzle
   * input), but no computer to run it on. Fortunately, he does remember that
   * the official North Pole hard copy of pi is item number 2026. You should be
   * able to feed that item number into the software to get the location of pi.
   *
   * The logistics software runs on a computer that has only a single register
   * called the accumulator, or acc for short. The software is written in a
   * simple but unusual assembly language which only has two instructions:
   *
   * - acc = acc + X takes the current value of the accumulator, adds X to it,
   *   and stores the result back into the accumulator.
   * - acc = X - acc takes the value X, subtracts the value of the accumulator
   *   from it, and stores the result into the accumulator.
   *
   * So, if the accumulator contains 11, the instruction acc = acc + -3 would
   * change the accumulator to 8. After that, the instruction acc = 93 - acc
   * would change the accumulator to 85.
   *
   * Optionally, any instruction can be modified by a single conditional
   * expression which appears after the instruction. This condition can be in
   * one of two forms:
   *
   * - ... if acc < Y means the instruction is only run if the accumulator's
   *   value is less than Y.
   * - ... if acc > Y means the instruction is only run if the accumulator's
   *   value is greater than Y.
   *
   * So, if the accumulator starts with the value 90, running the instruction
   * acc = acc + 10 if acc < 100 would change the accumulator to 100. If the
   * same instruction were run a second time, it would do nothing, leaving 100
   * in the accumulator.
   *
   * For example, suppose you had the following logistics software:
   *
   * acc = acc + 48 if acc < 460
   * acc = 1538 - acc
   * acc = 2109 - acc if acc > 1055
   * acc = acc + 513
   * acc = acc + -8 if acc > 1554
   * acc = 3937 - acc
   * acc = 4773 - acc if acc > 2385
   * acc = acc + 1 if acc > 2380
   * acc = 4765 - acc if acc < 2382
   * acc = acc + -1 if acc < 2384
   * acc = 4769 - acc if acc < 2385
   * acc = acc + -359
   *
   * To run the program, initialize the accumulator to the item number of the
   * item you would like to locate, 2026. Then, execute each instruction from
   * top to bottom. Afterward, the accumulator will contain the ID of the
   * location where that item is stored.
   *
   * In the above example, running the logistics software on item number 2026
   * produces a location ID of 3545.
   *
   * What location ID does the logistics software report for item number 2026?
   */

  def solve1(instructions: Vector[String], start: Long): Long =
    instructions.foldLeft(start): (acc, line) =>
      line match
        case s"acc = acc + $a if acc < $b" => if acc < b.toLong then acc + a.toLong else acc
        case s"acc = acc + $a if acc > $b" => if acc > b.toLong then acc + a.toLong else acc
        case s"acc = acc - $a if acc < $b" => if acc < b.toLong then acc - a.toLong else acc
        case s"acc = acc - $a if acc > $b" => if acc > b.toLong then acc - a.toLong else acc
        case s"acc = $a + acc if acc < $b" => if acc < b.toLong then a.toLong + acc else acc
        case s"acc = $a + acc if acc > $b" => if acc > b.toLong then a.toLong + acc else acc
        case s"acc = $a - acc if acc < $b" => if acc < b.toLong then a.toLong - acc else acc
        case s"acc = $a - acc if acc > $b" => if acc > b.toLong then a.toLong - acc else acc
        case s"acc = acc + $a" => acc + a.toLong
        case s"acc = acc - $a" => acc - a.toLong
        case s"acc = $a + acc" => a.toLong + acc
        case s"acc = $a - acc" => a.toLong - acc

  override lazy val answer1: Long = solve1(lines, 2026)

  /**
   * Part 2:
   * 
   * You and the other Elves head over to the location you identified. However,
   * instead of finding the official North Pole hard copy of pi, you only find a
   * book titled "Warehouse Logistics Software Operation Manual".
   *
   * According to the manual, someone misremembered what the logistics software
   * actually does. Rather than taking an item number and returning its location
   * ID, the logistics software actually takes a location ID and returns the
   * item number of the item stored there.
   *
   * Location IDs are integers, but are otherwise unconstrained; they can even
   * be negative! The Elves need the complete hard copy of pi and can't afford
   * to miss any pieces, so you need to figure out every location ID which
   * produces the item number of the hard copy, 2026.
   *
   * In the above example, there are exactly 40 location IDs which produce item
   * number 2026:
   *
   * 412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447,
   * 448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477,
   * 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507
   * 
   * How many location IDs produce item number 2026?
   */

  type Interval = (min: Long, max: Long)

  val everything: Interval = (Long.MinValue, Long.MaxValue)
  val nothing: Interval = (1L, 0L)

  def shift(delta: Long): Interval => Interval =
    (interval: Interval) => (interval.min + delta, interval.max + delta)

  def reflect(value: Long): Interval => Interval =
    (interval: Interval) => (value - interval.max, value - interval.min)

  def lessThan(bound: Long): (Interval, Interval) =
    ((Long.MinValue, bound - 1), (bound, Long.MaxValue))

  def greaterThan(bound: Long): (Interval, Interval) =
    ((bound + 1, Long.MaxValue), (Long.MinValue, bound))

  val always: (Interval, Interval) = (everything, nothing)

  def clip(interval: Interval, bounds: Interval): Option[Interval] =
    val result = (min = interval.min max bounds.min, max = interval.max min bounds.max)
    when(result.min <= result.max)(result)

  def normalize(intervals: Vector[Interval]): Vector[Interval] =
    intervals.sortBy(_.min).foldLeft(Vector.empty[Interval]): (merged, next) =>
      merged.lastOption match
        case Some(min, max) if next.min <= max + 1 => merged.init :+ (min, max max next.max)
        case _                                     => merged :+ next

  /**
   * given that `acc` ends up somewhere in `interval` after this
   * instruction, which values could `acc` have had *before* it?
   */
  def preimage(instruction: String, interval: Interval): Vector[Interval] =
    val (inverse, condition) = instruction match
      case s"acc = acc + $a if acc < $b" => ( shift(-a.toLong), lessThan(b.toLong))
      case s"acc = acc + $a if acc > $b" => ( shift(-a.toLong), greaterThan(b.toLong))
      case s"acc = acc + $a"             => ( shift(-a.toLong), always)
      case s"acc = $a - acc if acc < $b" => (reflect(a.toLong), lessThan(b.toLong))
      case s"acc = $a - acc if acc > $b" => (reflect(a.toLong), greaterThan(b.toLong))
      case s"acc = $a - acc"             => (reflect(a.toLong), always)
    clip(inverse(interval), condition.left).toVector ++ clip(interval, condition.right).toVector

  def solve2(instructions: Vector[String], goal: Long): Long =
    val search    = (min = goal, max = goal)
    val solutions = instructions.foldRight(Vector(search)): (instruction, result) =>
      val previous = result.flatMap(interval => preimage(instruction, interval))
      normalize(previous)
    solutions.map(interval => interval.max - interval.min + 1).sum

  override lazy val answer2: Long = solve2(lines, 2026)
