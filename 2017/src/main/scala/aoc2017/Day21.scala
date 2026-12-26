package aoc2017

import nmcb.*
import nmcb.predef.*

import scala.annotation.tailrec

object Day21 extends AoC:

  /**
   * Part 1:
   *
   * You find a program trying to generate some art. It uses a strange process
   * that involves repeatedly enhancing the detail of an image through a set of
   * rules.
   *
   * The image consists of a two-dimensional square grid of pixels that are
   * either on (#) or off (.). The program always begins with this pattern:
   *
   * .#.
   * ..#
   * ###
   *
   * Because the pattern is both 3 pixels wide and 3 pixels tall, it is said to
   * have a size of 3.
   *
   * Then, the program repeats the following process:
   *
   * - If the size is evenly divisible by 2, break the pixels up into 2x2
   *   squares, and convert each 2x2 square into a 3x3 square by following the
   *   corresponding enhancement rule.
   * - Otherwise, the size is evenly divisible by 3; break the pixels up into
   *   3x3 squares, and convert each 3x3 square into a 4x4 square by following
   *   the corresponding enhancement rule.
   *
   * Because each square of pixels is replaced by a larger one, the image gains
   * pixels and so its size increases.
   *
   * The artist's book of enhancement rules is nearby (your puzzle input);
   * however, it seems to be missing rules. The artist explains that sometimes,
   * one must rotate or flip the input pattern to find a match. (Never rotate or
   * flip the output pattern, though.) Each pattern is written concisely: rows
   * are listed as single units, ordered top-down, and separated by slashes. For
   * example, the following rules correspond to the adjacent patterns:
   *
   * ../.#  =  ..
   *           .#
   *
   *                 .#.
   * .#./..#/###  =  ..#
   *                 ###
   *
   *                         #..#
   * #..#/..../#..#/.##.  =  ....
   *                         #..#
   *                         .##.
   *
   * When searching for a rule to use, rotate and flip the pattern as necessary.
   * For example, all of the following patterns match the same rule:
   *
   * .#.   .#.   #..   ###
   * ..#   #..   #.#   ..#
   * ###   ###   ##.   .#.
   *
   * Suppose the book contained the following two rules:
   *
   * ../.# => ##./#../...
   * .#./..#/### => #..#/..../..../#..#
   *
   * As before, the program begins with this pattern:
   *
   * .#.
   * ..#
   * ###
   *
   * The size of the grid (3) is not divisible by 2, but it is divisible by 3.
   * It divides evenly into a single square; the square matches the second rule,
   * which produces:
   *
   * #..#
   * ....
   * ....
   * #..#
   *
   * The size of this enhanced grid (4) is evenly divisible by 2, so that rule
   * is used. It divides evenly into four squares:
   *
   * #.|.#
   * ..|..
   * --+--
   * ..|..
   * #.|.#
   *
   * Each of these squares matches the same rule (../.# => ##./#../...), three
   * of which require some flipping and rotation to line up with the rule. The
   * output for the rule is the same in all four cases:
   *
   * ##.|##.
   * #..|#..
   * ...|...
   * ---+---
   * ##.|##.
   * #..|#..
   * ...|...
   *
   * Finally, the squares are joined into a new grid:
   *
   * ##.##.
   * #..#..
   * ......
   * ##.##.
   * #..#..
   * ......
   *
   * Thus, after 2 iterations, the grid contains 12 pixels that are on.
   *
   * How many pixels stay on after 5 iterations?
   */

  type Grid = Vector[String]

  extension (grid: Grid)

    def flipH: Grid =
      grid.map(_.reverse)

    def flipV: Grid =
      grid.reverse

    def rotate90: Grid =
      grid.transpose.map(_.mkString("").reverse)

    def rotate180: Grid =
      rotate90.rotate90

    def rotate270: Grid =
      rotate180.rotate90

    def chop(n: Int): Vector[Vector[Grid]] =
      val chopSize = grid.size / n
      for y <- (0 until chopSize).toVector yield
        for x <- (0 until chopSize).toVector yield
          val chopped =
            for
              iy <- 0 until n
              ix <- 0 until n
            yield
              grid(y * n + iy)(x * n + ix)
          Grid.fromIndexedSeq(chopped)

    def evenlyDivisibleBy2: Boolean =
      grid.size % 2 == 0

    def apply(rules: Vector[Rule]): Grid =
      rules.findFirst(_.applies(grid)).output

  object Grid:

    def fromString(s: String): Grid =
      val size = math.sqrt(s.filterNot(_ == '/').length).toInt
      s.grouped(size).toVector

    def fromIndexedSeq(s: IndexedSeq[Char]): Grid =
      fromString(s.mkString(""))

    val flips: Vector[Grid => Grid] =
      Vector(identity, flipV, flipH)

    val rotations: Vector[Grid => Grid] =
      Vector(identity, rotate90, rotate180, rotate270)

    val transformations: Vector[Grid => Grid] =
      flips.flatMap(flip => rotations.map(rotate => flip.andThen(rotate)))

    val init: Grid =
      fromString(".#...####")

  case class Rule(pattern: Grid, output: Grid):

    val patterns: Set[Grid] =
      Grid.transformations.map(transformation => transformation(pattern)).toSet

    def applies(grid: Grid): Boolean =
      patterns.contains(grid)

  object Rule:

    def fromLine(s: String): Rule =
      s.filterNot(_ == '/') match
        case s"$p => $o" => Rule(Grid.fromString(p), Grid.fromString(o))

  private val rules: Vector[Rule] = lines.map(Rule.fromLine)

  extension (chopped: Vector[Vector[Grid]])

    def mapGrid(f: Grid => Grid): Vector[Vector[Grid]] =
      chopped.map(_.map(f))

    def toGrid: Grid =

      val choppedGridSize: Int =
        chopped.head.head.size

      val gridSize: Int =
        chopped.size * choppedGridSize

      val chars: IndexedSeq[Char] =
        for
          y <- 0 until gridSize
          x <- 0 until gridSize
        yield
          chopped(y / choppedGridSize)(x / choppedGridSize)(y % choppedGridSize)(x % choppedGridSize)

      Grid.fromIndexedSeq(chars)

  def solve(grid: Grid, allRules: Vector[Rule], iterations: Int): Int =
    @tailrec
    def loop(iteration: Int, accumulator: Grid): Int =
      if iteration >= iterations then
        accumulator.flatten.count(_ == '#')
      else
        val chopSize = if accumulator.size % 2 == 0 then 2 else 3
        val rules    = allRules.filter(_.pattern.size == chopSize)
        val next     = accumulator.chop(chopSize).mapGrid(_.apply(rules)).toGrid
        loop(iteration = iteration + 1, accumulator = next)
    loop(0, grid)

  override lazy val answer1: Int = solve(Grid.init, rules, 5)

  /**
   * Part 2:
   *
   * How many pixels stay on after 18 iterations?
   */

  override lazy val answer2: Int = solve(Grid.init, rules, 18)
