package aoc2018

import nmcb.*
import nmcb.Cycle.find
import nmcb.pos.*
import nmcb.predef.*

import scala.collection.Iterator.iterate

object Day18 extends AoC:

  extension (area: Grid[Char])

    def wooded: Int =
      area.count(_ == '|')

    def lumberyards: Int =
      area.count(_ == '#')

    def resourceValue: Int =
      wooded * lumberyards

    def surroundedBy(p: Pos, c: Char): Int =
      p.adjoint8.filter(area.within).count(p => area.get(p) == c)

    def next: Grid[Char] =
      area.mapElement: (p, c) =>
        c match
          case '.' => if surroundedBy(p, '|') >= 3 then '|' else '.'
          case '|' => if surroundedBy(p, '#') >= 3 then '#' else '|'
          case '#' => if surroundedBy(p, '#') >= 1 && surroundedBy(p, '|') >= 1 then '#' else '.'

  val landscape: Grid[Char] = Grid.fromLines(lines)

  override lazy val answer1: Int = iterate(landscape)(_.next).nth(10).resourceValue
  override lazy val answer2: Int = find(landscape, _.next).simulate(1000000000).resourceValue
