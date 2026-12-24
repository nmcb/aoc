package aoc2016

import nmcb.*
import nmcb.predef.*
import nmcb.pos.*

object Day24 extends AoC:

  type Node      = Int
  type Grid      = Set[Pos]
  type Nodes     = Map[Node, Pos]
  type Distances = Map[Node, Map[Node, Int]]
  type Routes    = Vector[Vector[Node]]
  
  val grid: Grid   = Grid.fromLines(lines).filterNot(_.element == '#').map(_.pos)
  val nodes: Nodes = Grid.fromLines(lines).filter(_.element.isDigit).map(d => d.element.asDigit -> d.pos).toMap

  val distanceBetweenMemo: Memo[(Pos, Pos), Int] = Memo.empty

  def distanceBetween(grid: Grid, from: Pos, to: Pos): Int =
    distanceBetweenMemo.memoize((from, to)):
      Paths.bfs[Pos](from, _.adjoint4.intersect(grid), _ == to).distance.getOrElse(0)

  def distancesBetween(grid: Grid, nodes: Nodes): Distances =
    nodes.transform: (_, start) =>
      nodes.transform: (_, end) =>
        distanceBetween(grid, start, end)

  /** brute force */
  def minSteps(grid: Grid, nodes: Nodes, path: Vector[Node] => Vector[Node]): Int =
    val distances = distancesBetween(grid, nodes)
    def steps(path: Vector[Node]) = path.slidingPairs.map((from, to) => distances(from)(to)).sum
    (1 to nodes.keys.max)
      .toVector
      .permutations
      .map(path)
      .map(steps)
      .min

  override lazy val answer1: Int = minSteps(grid, nodes, 0 +: _)
  override lazy val answer2: Int = minSteps(grid, nodes, 0 +: _ :+ 0)
