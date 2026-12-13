package aoc2023

import nmcb.*
import nmcb.pos.{*, given}

import scala.collection.mutable

/** @see Credits - https://github.com/merlinorg */
object Day23 extends AoC:
  
  val prohibited: Map[Dir, Char] =
    Map(Dir.W -> '>', Dir.N -> 'v', Dir.S -> '^', Dir.E -> '<')

  type Graph = Map[Pos, Vector[(Pos, Int)]]

  extension (grid: Grid[Char])

    def isEdge(loc: Pos): Boolean =
      loc.adjoint4.count(adj => grid.within(adj) && grid.peek(adj) != '#') > 2

    def computeEdges(from: Pos, to: Pos): Vector[(Pos, Int)] =
      val results = mutable.ListBuffer.empty[(Pos, Int)]
      def loop(p: Pos, visited: Set[Pos], length: Int): Unit =
        if p == to || isEdge(p) && p != from then
          results.addOne(p -> length)
        else if !visited.contains(p) then
          for
            d <- Dir.values
            n  = p step d
            if grid.within(n) && grid.peek(n) != '#' && grid.peek(n) != prohibited(d)
          do
            loop(n, visited + p, length + 1)
      loop(from, Set.empty, 0)
      results.toVector

    private def computeGraph(from: Pos, to: Pos): Graph =
      val result = mutable.Map.empty[Pos, Vector[(Pos, Int)]]
      def loop(p: Pos): Unit =
        val edges = computeEdges(p, to)
        result.update(p, edges)
        for
          (next, _) <- edges
          if !result.contains(next)
        do loop(next)
      loop(from)
      result.toMap

  def solve1(grid: Grid[Char]): Int =
    val from  = (0, 1)
    val to    = (grid.sizeX - 2, grid.sizeY - 1)
    val graph = grid.computeGraph(from, to)

    /**
     * The following works but takes 10+ seconds to complete.
     *
     * def loop(p: Pos, visited: Set[Pos], length: Int, longest: Int): Int =
     *   if p == to then
     *     length max longest
     *   else
     *     val lengths =
     *       for
     *         (next, distance) <- graph(p)
     *         if !visited.contains(next)
     *       yield
     *         loop(next, visited + p, length + distance, longest)
     *     (lengths :+ longest).max
     *   loop(from, Set.empty, 0, 0)
     *
     * So we:
     *
     * - Index the graph nodes to Ints and stores edges in arrays, so the longest-path
     *   search no longer uses maps, sets, or per-call vector allocations.
     * - Visited nodes are tracked with a `Long` bitmask, guarded by a `require` for at
     *   most 64 nodes.
     * - When the exit has exactly one predecessor, reaching that node forces the final
     *   step to the exit, which prunes the search. This holds for both the directed
     *   part 1 graph and the undirected part 2 graph.
     */

    // index the nodes, so the search runs on arrays with a bitmask of visited nodes
    val nodes = (graph.keySet ++ graph.values.flatten.map((next, _) => next)).toVector
    require(nodes.size <= 64, s"too many nodes: ${nodes.size}")
    val index = nodes.zipWithIndex.toMap
    val edges = nodes.map(n => graph.getOrElse(n, Vector.empty))
    val nexts = edges.map(_.map((next, _) => index(next)).toArray).toArray
    val dists = edges.map(_.map((_, distance) => distance).toArray).toArray
    val start = index(from)
    val end   = index(to)

    // when the exit has a single predecessor, arriving there forces the step to the exit
    val gates = nexts.indices.filter(i => nexts(i).contains(end))
    val gate  = if gates.size == 1 then gates.head else -1
    val gateDistance = if gate >= 0 then dists(gate)(nexts(gate).indexOf(end)) else 0

    var longest = 0
    def loop(p: Int, visited: Long, length: Int): Unit =
      if p == end then
        if length > longest then longest = length
      else if p == gate then
        if length + gateDistance > longest then longest = length + gateDistance
      else
        val seen = visited | (1L << p)
        val ns = nexts(p)
        val ds = dists(p)
        var i = 0
        while i < ns.length do
          val next = ns(i)
          if (seen & (1L << next)) == 0L then loop(next, seen, length + ds(i))
          i += 1
    loop(start, 0L, 0)
    longest

  def solve2(board: Grid[Char]): Int =
    solve1(board.map(c => if c != '#' then '.' else c))


  override lazy val answer1: Int = solve1(Grid.fromLines(lines))
  override lazy val answer2: Int = solve2(Grid.fromLines(lines))
