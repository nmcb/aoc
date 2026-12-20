package aoc2024

import nmcb.*
import nmcb.pos.*

import scala.annotation.*

object Day18 extends AoC:

  import Pos.*

  val bytes: Vector[Pos] = lines.map(_.split(',')).map(_.toPos)
  val memory: Grid[Char] = Grid.fill(71, 71, '.')

  override lazy val answer1: Int =
    val fallen = bytes.take(1024).foldLeft(memory)(_.updated(_, '#'))
    Paths.bfs[Pos](fallen.minPos, _.adjointWithinGrid(fallen, _.element == '.'), _ == fallen.maxPos).distance.get

  @tailrec
  def loop(todo: Vector[Pos], grid: Grid[Char]): Pos =
    val test     = grid.updated(todo.head, '.')
    val distance = Paths.bfs[Pos](test.minPos, _.adjointWithinGrid(test, _.element == '.'), _ == test.maxPos).distance
    if distance.isEmpty then loop(todo.tail, test) else todo.head

  override lazy val answer2: Pos = loop(bytes.reverse, bytes.foldLeft(memory)(_.updated(_, '#')))
