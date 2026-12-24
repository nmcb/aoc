package aoc2016

import nmcb.*
import nmcb.predef.*
import nmcb.pos.*

object Day24 extends AoC:

  /**
   * Part 1:
   *
   * You've finally met your match; the doors that provide access to the roof
   * are locked tight, and all of the controls and related electronics are
   * inaccessible. You simply can't reach them.
   *
   * The robot that cleans the air ducts, however, can.
   *
   * It's not a very fast little robot, but you reconfigure it to be able to
   * interface with some of the exposed wires that have been routed through
   * the HVAC system. If you can direct it to each of those locations, you
   * should be able to bypass the security controls.
   *
   * You extract the duct layout for this area from some blueprints you
   * acquired and create a map with the relevant locations marked (your puzzle
   * input). 0 is your current location, from which the cleaning robot embarks;
   * the other numbers are (in no particular order) the locations the robot
   * needs to visit at least once each. Walls are marked as #, and open
   * passages are marked as .. Numbers behave like open passages.
   *
   * For example, suppose you have a map like the following:
   *
   * ###########
   * #0.1.....2#
   * #.#######.#
   * #4.......3#
   * ###########
   *
   * To reach all of the points of interest as quickly as possible, you would
   * have the robot take the following path:
   *
   * - 0 to 4 (2 steps)
   * - 4 to 1 (4 steps; it can't move diagonally)
   * - 1 to 2 (6 steps)
   * - 2 to 3 (2 steps)
   *
   * Since the robot isn't very fast, you need to find it the shortest route.
   * This path is the fewest steps (in the above example, a total of 14)
   * required to start at 0 and then visit every other location at least once.
   *
   * Given your actual map, and starting from location 0, what is the fewest
   * number of steps required to visit every non-0 number marked on the map at
   * least once?
   */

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

  /**
   * Part 2:
   *
   * Of course, if you leave the cleaning robot somewhere weird, someone is
   * bound to notice.
   *
   * What is the fewest number of steps required to start at 0, visit every
   * non-0 number marked on the map at least once, and then return to 0?
   */

  override lazy val answer2: Int = minSteps(grid, nodes, 0 +: _ :+ 0)
