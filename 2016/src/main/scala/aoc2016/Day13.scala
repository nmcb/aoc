package aoc2016

import nmcb.*
import nmcb.pos.{*, given}

import scala.collection.*

object Day13 extends AoC:

  val favorite = 1352

  extension (p: Pos)
  
    def isOpen: Boolean =
      val number = p.x * p.x + 3 * p.x + 2 * p.x * p.y + p.y + p.y * p.y + favorite
      val binary = number.toBinaryString
      binary.count(_ == '1') % 2 == 0

    def candidates: Set[Pos] =
      p.adjoint4.filter(c => c.x >= 0 && c.y >= 0)


  /** breadth first search */
  def solve1(start: Pos, target: Pos): Int =
    Paths.bfs(start, _.candidates.filter(_.isOpen), _ == target).distance.get

  /** breadth first search */
  def solve2(start: Pos): Map[Pos, Int] =
    Paths.bfs(start, _.candidates.filter(p => p.isOpen && (p.x - start.x).abs + (p.y - start.y).abs <= 50)).distances.filter(_._2 <= 50)

  override lazy val answer1: Int = solve1(start = (1, 1), target = (31, 39))
  override lazy val answer2: Int = solve2(start = (1,1)).size
