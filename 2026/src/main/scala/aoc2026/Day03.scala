package aoc2026

import nmcb.*
import nmcb.pos.*

import scala.collection.*

object Day03 extends AoC:

  /**
   * Part 1:
   *
   * a grid where each position either contains a tree (#) or just ground (.).
   * Your job is to count the number of times that four trees occur exactly at
   * the four corners of a grid-aligned square.
   *
   * For example, each of these small maps contains one square:
   *
   * #...#
   * .....
   * .....
   * .....
   * #...#
   *
   * .#..#
   * .....
   * .....
   * .#..#
   * .....
   *
   * .....
   * .....
   * .##..
   * .##..
   * .....
   *
   * #.###
   * .##.#
   * ##.##
   * .#.#.
   * .##.#
   *
   * These maps each contain two squares:
   *
   * #..#
   * .##.
   * .##.
   * #..#
   *
   * #...#
   * .....
   * ..#.#
   * .....
   * #.#.#
   *
   * #...#..
   * .......
   * ..#...#
   * .......
   * #...#..
   * .......
   * ..#...#
   *
   * .##..
   * .##.#
   * .....
   * #.##.
   * ..##.
   *
   * This map contains 5 squares (four small and one large):
   *
   * #.#.#
   * .....
   * #.#.#
   * .....
   * #.#.#
   *
   * This map contains 30 squares:
   *
   * #####
   * #####
   * #####
   * #####
   * #####
   *
   * Analyse your map of all the trees in the area. How many squares does
   * the map contain?
   */

  val trees: Set[Pos] = Grid.fromLines(lines).findAll('#')

  type Square = Set[Pos]

  def countGridAlignedSquares(trees: Set[Pos]): Int =
    val count =
      trees
        .toSeq
        .combinations(2)
        .count: // diagonals, two per square
          case Seq(p1, p2) =>
            val dx = (p1.x - p2.x).abs
            val dy = (p1.y - p2.y).abs
            val p3 = (p1.x, p2.y) // right-angled diagonal
            val p4 = (p2.x, p1.y)
            dx > 0 && dy > 0 && dx == dy && trees.contains(p3) && trees.contains(p4)
          case _ =>
            false
    count / 2

  override lazy val answer1: Int = countGridAlignedSquares(trees)

  /**
   * Part 2:
   *
   * As you're finishing your analysis, one of the Elves points out that
   * the local afforestation protocols don't actually require that the trees
   * be planted in a grid-aligned way. The resulting squares might be rotated!
   *
   * Your job is once again to count squares, but now, you'll need to include
   * squares at any rotation. For example, these maps each contain one square:
   *
   * #...#
   * .....
   * .....
   * .....
   * #...#
   *
   * .#...
   * ....#
   * .....
   * #....
   * ...#.
   *
   * ..#..
   * .....
   * #...#
   * .....
   * ..#..
   *
   * ....#..
   * .......
   * #......
   * .......
   * ......#
   * .......
   * ..#....
   *
   * These maps each contain 6 squares (four small squares, a medium square,
   * and a large square):
   *
   * #..#..#
   * .......
   * .......
   * #..#..#
   * .......
   * .......
   * #..#..#
   *
   * ..#....
   * ....#..
   * .#....#
   * ...#...
   * #....#.
   * ..#....
   * ....#..
   *
   * This map contains 5 squares:
   *
   * #.###
   * .##.#
   * ##.##
   * .#.#.
   * .##.#
   *
   * This map contains 196 squares:
   *
   * #######
   * #######
   * #######
   * #######
   * #######
   * #######
   * #######
   *
   * Analyse your map again. Allowing for rotated squares, how many squares
   * does the map contain?
   */

  def countAllSquares(trees: Set[Pos]): Int =
    val count =
      trees
        .toSeq
        .combinations(2)
        .map: // sides, four per square
          case Seq(p1, p2) =>
            val dx = p2.x - p1.x
            val dy = p2.y - p1.y
            val p3 = (p1.x - dy, p1.y + dx) // rotate +90 degrees
            val p4 = (p2.x - dy, p2.y + dx)
            val p5 = (p1.x + dy, p1.y - dx) // rotate -90 degrees
            val p6 = (p2.x + dy, p2.y - dx)
            var found = 0
            if trees.contains(p3) && trees.contains(p4) then found += 1
            if trees.contains(p5) && trees.contains(p6) then found += 1
            found
          case _ => 0
        .sum
    count / 4

  override lazy val answer2: Int = countAllSquares(trees)

