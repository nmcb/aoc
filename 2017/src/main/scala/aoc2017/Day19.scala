package aoc2017

import nmcb.*
import nmcb.pos.*
import nmcb.predef.*

import scala.collection.Iterator.iterate

object Day19 extends AoC:

  /**
   * Part 1:
   *
   * Somehow, a network packet got lost and ended up here. It's trying to
   * follow a routing diagram (your puzzle input), but it's confused about
   * where to go.
   *
   * Its starting point is just off the top of the diagram. Lines (drawn
   * with |, -, and +) show the path it needs to take, starting by going
   * down onto the only line connected to the top of the diagram. It needs
   * to follow this path until it reaches the end (located somewhere within
   * the diagram) and stop there.
   *
   * Sometimes, the lines cross over each other; in these cases, it needs
   * to continue going the same direction, and only turn left or right
   * when there's no other option. In addition, someone has left letters
   * on the line; these also don't change its direction, but it can use
   * them to keep track of where it's been. For example:
   *
   *     |
   *     |  +--+
   *     A  |  C
   * F---|----E|--+
   *     |  |  |  D
   *     +B-+  +--+
   *
   * Given this diagram, the packet needs to take the following path:
   *
   * - Starting at the only line touching the top of the diagram, it must
   *   go down, pass through A, and continue onward to the first +.
   * - Travel right, up, and right, passing through B in the process.
   * - Continue down (collecting C), right, and up (collecting D).
   * - Finally, go all the way left through E and stopping at F.
   *
   * Following the path to the end, the letters it sees on its path are ABCDEF.
   *
   * The little packet looks up at you, hoping you can help it find the way.
   * What letters will it see (in the order it would see them) if it follows
   * the path? (The routing diagram is very wide; make sure you view it without
   * line wrapping.)
   */

  case class Tracer(grid: Grid[Char], pos: Pos, dir: Pos):

    def char: Char      = grid.getOrElse(pos, ' ')
    def isPath: Boolean = char != ' '

    def next: Tracer =
      grid.getOrElse(pos + dir, ' ') match
        case '+' =>
          val turns = Pos.offset4 - dir - (-dir)
          val turn  = turns.findFirst(turn => grid.getOrElse(pos + dir + turn, ' ') != ' ')
          copy(pos = pos + dir, dir = turn)
        case _ =>
          copy(pos = pos + dir, dir = dir)

    def tracePath: Vector[Char] =
      iterate(this)(_.next).takeWhile(_.isPath).map(_.char).toVector

  object Tracer:

    def attachTo(grid: Grid[Char]): Tracer =
      Tracer(grid = grid, pos  = (x = grid.row(0).indexOf('|'), y = 0), dir  = (x = 0, y = 1))
  
  val grid: Grid[Char] = Grid.fromLines(lines)

  override lazy val answer1: String = Tracer.attachTo(grid).tracePath.filter(_.isLetter).mkString("")

  /**
   * Part 2:
   *
   * The packet is curious how many steps it needs to go.
   *
   * For example, using the same routing diagram from the example above...
   *
   *     |
   *     |  +--+
   *     A  |  C
   * F---|--|-E|--+
   *     |  |  |  D
   *     +B-+  +--+
   *
   * ...the packet would go:
   *
   * - 6 steps down (including the first line at the top of the diagram).
   * - 3 steps right.
   * - 4 steps up.
   * - 3 steps right.
   * - 4 steps down.
   * - 3 steps right.
   * - 2 steps up.
   * - 13 steps left (including the F it stops on).
   *
   * This would result in a total of 38 steps.
   */
  override lazy val answer2: Int = Tracer.attachTo(grid).tracePath.size
