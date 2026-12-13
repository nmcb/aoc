package aoc2016

import nmcb.*
import nmcb.predef.*
import nmcb.pos.{*, given}

object Day24 extends AoC:

  type Grid      = Set[Pos]
  type Nodes     = Map[Int, Pos]
  type Distances = Map[Int, Map[Int, Int]]
  type Routes    = Vector[Vector[Int]]
  
  val grid: Grid =
    val grid =
      for
        y <- lines.indices
        x <- lines.head.indices if lines(y)(x) != '#'
      yield
        (x = x, y = y)
    grid.toSet

  val nodes: Nodes =
    val nodes =
      for
        y <- lines.indices
        x <- lines.head.indices if lines(y)(x).isDigit
      yield
        lines(y)(x).asDigit -> Pos.of(x, y)
    nodes.toMap

  val distancesMemo: Memo[(Pos, Pos), Int] = Memo.empty

  extension (grid: Grid)

    /** breath first search */
    def distance(start: Pos, end: Pos): Int =
      distancesMemo.memoize((start, end)):
        Paths.bfs(start, _.adjoint4.intersect(grid), _ == end).distance.getOrElse(0)

    def distances(nodes: Nodes): Distances =
      nodes.transform: (_, start) =>
        nodes.transform: (_, end) =>
          distance(start, end)

  /** brute force */
  def shortestPath(distances: Distances, routes: Routes): Int =
    routes
      .map: route =>
        route
          .sliding(2)
          .map: step =>
            distances(step.head)(step.last)
          .sum
      .min

  def solve1(grid: Grid, nodes: Nodes): Int =
    val graph  = grid.distances(nodes)
    val routes = (1 to nodes.keys.max).toVector.permutations.map(0 +: _).toVector
    shortestPath(graph, routes)

  def solve2(grid: Grid, nodes: Nodes): Int =
    val graph  = grid.distances(nodes)
    val routes = (1 to nodes.keys.max).toVector.permutations.map(0 +: _ :+ 0).toVector
    shortestPath(graph, routes)


  override lazy val answer1: Int = solve1(grid, nodes)
  override lazy val answer2: Int = solve2(grid, nodes)
