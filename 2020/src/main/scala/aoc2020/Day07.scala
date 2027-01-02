package aoc2020

import nmcb.*

import scala.annotation.tailrec
import scala.util.matching.Regex

object Day07 extends AoC:

  /**
   * Part 1:
   *
   * You land at the regional airport in time for your next flight. In fact,
   * it looks like you'll even have time to grab some food: all flights are
   * currently delayed due to issues in luggage processing.
   *
   * Due to recent aviation regulations, many rules (your puzzle input) are
   * being enforced about bags and their contents; bags must be color-coded
   * and must contain specific quantities of other color-coded bags.
   * Apparently, nobody responsible for these regulations considered how long
   * they would take to enforce!
   *
   * For example, consider the following rules:
   *
   * - light red bags contain 1 bright white bag, 2 muted yellow bags.
   * - dark orange bags contain 3 bright white bags, 4 muted yellow bags.
   * - bright white bags contain 1 shiny gold bag.
   * - muted yellow bags contain 2 shiny gold bags, 9 faded blue bags.
   * - shiny gold bags contain 1 dark olive bag, 2 vibrant plum bags.
   * - dark olive bags contain 3 faded blue bags, 4 dotted black bags.
   * - vibrant plum bags contain 5 faded blue bags, 6 dotted black bags.
   * - faded blue bags contain no other bags.
   * - dotted black bags contain no other bags.
   *
   * These rules specify the required contents for 9 bag types. In this
   * example, every faded blue bag is empty, every vibrant plum bag contains 11
   * bags (5 faded blue and 6 dotted black), and so on.
   *
   * You have a shiny gold bag. If you wanted to carry it in at least one other
   * bag, how many different bag colors would be valid for the outermost bag?
   * (In other words: how many colors can, eventually, contain at least one
   * shiny gold bag?)
   *
   * In the above rules, the following options would be available to you:
   *
   * - A bright white bag, which can hold your shiny gold bag directly.
   * - A muted yellow bag, which can hold your shiny gold bag directly, plus
   *   some other bags.
   * - A dark orange bag, which can hold bright white and muted yellow bags,
   *   either of which could then hold your shiny gold bag.
   * - A light red bag, which can hold bright white and muted yellow bags,
   *   either of which could then hold your shiny gold bag.
   *
   * So, in this example, the number of bag colors that can eventually contain
   * at least one shiny gold bag is 4.
   *
   * How many bag colors can eventually contain at least one shiny gold bag?
   * (The list of rules is quite long; make sure you get all of it.)
   */

  val Line: Regex = """(\w+)\s(\w+)\sbags\scontain\s(.+).""".r
  val Bags: Regex = """(\d+)\s(\w+)\s(\w+)\sbag[s]?""".r

  type Color = String
  type Bags  = Vector[Bag]
  case class Bag(from: Color, to: Option[Color], count: Int)

  val bags: Bags = lines.flatMap:
    case Line(from1, from2, contains) => contains.split(',').map(_.trim).collect:
      case Bags(count, to1, to2) => Bag(s"$from1 $from2", Some(s"$to1 $to2"), count.toInt)
      case _                     => Bag(s"$from1 $from2", None, 0)

  extension (bags: Bags)

    def parentsOf(to: Color): Vector[Color] =
      bags.filter(b => b.to.contains(to)).map(_.from)

    @tailrec
    def solve1(parents: Vector[Color], result: Vector[Color] = Vector.empty): Vector[Color] =
      if parents.isEmpty then
        result
      else
        val end = parents.filter(p => parentsOf(p).isEmpty)
        val rec = parents.filter(p => parentsOf(p).nonEmpty)
        solve1(rec.flatMap(p => parentsOf(p)).distinct, result ++ rec ++ end)

  override lazy val answer1: Int = bags.solve1(bags.parentsOf("shiny gold")).distinct.size

  /**
   * Part 2:
   *
   * It's getting pretty expensive to fly these days - not because of ticket
   * prices, but because of the ridiculous number of bags you need to buy!
   *
   * Consider again your shiny gold bag and the rules from the above example:
   *
   * - faded blue bags contain 0 other bags.
   * - dotted black bags contain 0 other bags.
   * - vibrant plum bags contain 11 other bags: 5 faded blue bags and 6 dotted
   *   black bags.
   * - dark olive bags contain 7 other bags: 3 faded blue bags and 4 dotted
   *   black bags.
   *
   * So, a single shiny gold bag must contain 1 dark olive bag (and the 7 bags
   * within it) plus 2 vibrant plum bags (and the 11 bags within each of
   * those): 1 + 1*7 + 2 + 2*11 = 32 bags!
   *
   * Of course, the actual rules have a small chance of going several levels
   * deeper than this example; be sure to count all of the bags, even if the
   * nesting becomes topologically impractical!
   *
   * Here's another example:
   *
   * - shiny gold bags contain 2 dark red bags.
   * - dark red bags contain 2 dark orange bags.
   * - dark orange bags contain 2 dark yellow bags.
   * - dark yellow bags contain 2 dark green bags.
   * - dark green bags contain 2 dark blue bags.
   * - dark blue bags contain 2 dark violet bags.
   * - dark violet bags contain no other bags.
   *
   * In this example, a single shiny gold bag must contain 126 other bags.
   *
   * How many individual bags are required inside your single shiny gold bag?
   */

  extension (bags: Bags)

    def childrenOf(from: Color): Vector[(Color, Int)] =
      bags.filter(b => b.from == from && b.to.isDefined).map(b => b.to.get -> b.count)

    def solve2(children: Vector[(Color, Int)]): Int =
      @tailrec
      def loop(todo: List[Vector[(Color, Int)]], multipliers: List[Int] = List(1), result: Int = 0): Int =
        todo.runtimeChecked match
          case Nil => result
          case Vector() :: rest => loop(rest, multipliers.tail, result)
          case ((child, count) +: next) :: rest =>
            val multiplier = multipliers.head
            val addition = count * multiplier
            val children = childrenOf(child)
            if children.isEmpty then
              loop(next :: rest, multipliers, result + addition)
            else
              loop(children :: next :: rest, addition :: multipliers, result + addition)

      loop(List(children))

  override lazy val answer2: Int = bags.solve2(bags.childrenOf("shiny gold"))
