package aoc2019

import nmcb.*
import nmcb.pos.*

object Day03 extends AoC:

  /**
   * Part 1:
   *
   * The gravity assist was successful, and you're well on your way to the
   * Venus refuelling station. During the rush back on Earth, the fuel
   * management system wasn't completely installed, so that's next on the
   * priority list.
   *
   * Opening the front panel reveals a jumble of wires. Specifically, two
   * wires are connected to a central port and extend outward on a grid.
   * You trace the path each wire takes as it leaves the central port, one
   * wire per line of text (your puzzle input).
   *
   * The wires twist and turn, but the two wires occasionally cross paths.
   * To fix the circuit, you need to find the intersection point closest to
   * the central port. Because the wires are on a grid, use the Manhattan
   * distance for this measurement. While the wires do technically cross right
   * at the central port where they both start, this point does not count, nor
   * does a wire count as crossing with itself.
   *
   * For example, if the first wire's path is R8,U5,L5,D3, then starting from
   * the central port (o), it goes right 8, up 5, left 5, and finally down 3:
   *
   * ...........
   * ...........
   * ...........
   * ....+----+.
   * ....|....|.
   * ....|....|.
   * ....|....|.
   * .........|.
   * .o-------+.
   * ...........
   *
   * Then, if the second wire's path is U7,R6,D4,L4, it goes up 7, right 6,
   * down 4, and left 4:
   *
   * ...........
   * .+-----+...
   * .|.....|...
   * .|..+--X-+.
   * .|..|..|.|.
   * .|.-X--+.|.
   * .|..|....|.
   * .|.......|.
   * .o-------+.
   * ...........
   *
   * These wires cross at two locations (marked X), but the lower-left one is
   * closer to the central port: its distance is 3 + 3 = 6.
   *
   * Here are a few more examples:
   *
   * - R75,D30,R83,U83,L12,D49,R71,U7,L72
   * - U62,R66,U55,R34,D71,R55,D58,R83 = distance 159
   * - R98,U47,R26,D63,R33,U87,L62,D20,R33,U53,R51
   * - U98,R91,D20,R16,D67,R40,U7,R15,U6,R7 = distance 135
   *
   * What is the Manhattan distance from the central port to the closest
   * intersection?
   */

  def append(wire: Vector[Pos], cmd: String): Vector[Pos] =

    val length: Int = cmd.drop(1).toInt
    val next: Pos   = wire.lastOption.getOrElse(Pos.origin)

    cmd.head match
      case 'R' => wire ++ (1 to length).map(i => (next.x + i, next.y))
      case 'L' => wire ++ (1 to length).map(i => (next.x - i, next.y))
      case 'U' => wire ++ (1 to length).map(i => (next.x, next.y + i))
      case 'D' => wire ++ (1 to length).map(i => (next.x, next.y - i))

  def wire(description: String): Vector[Pos] =
    description.split(',').foldLeft(Vector.empty)((wire,cmd) => append(wire, cmd))
  
  def distances(description1: String, description2: String): Vector[Pos] =
    wire(description1).toSet.intersect(wire(description2).toSet).toVector.sorted(using Pos.orderingByManhattanDistance)
  
  type Crossing = (Pos, Int)

  extension (crossing: Crossing)
    def pos: Pos   = crossing._1
    def count: Int = crossing._2

  def solve1(description1: String, description2: String): Int =
    distances(description1, description2).head.manhattanDistance(Pos.origin).toInt

  val Vector(description1, description2) = lines

  override lazy val answer1: Int = solve1(description1, description2)

  /**
   * Part 2:
   *
   * It turns out that this circuit is very timing-sensitive; you actually need
   * to minimize the signal delay.
   *
   * To do this, calculate the number of steps each wire takes to reach each
   * intersection; choose the intersection where the sum of both wires' steps is
   * lowest. If a wire visits a position on the grid multiple times, use the
   * steps value from the first time it visits that position when calculating
   * the total value of a specific intersection.
   *
   * The number of steps a wire takes is the total number of grid squares the
   * wire has entered to get to that location, including the intersection being
   * considered. Again consider the example from above:
   *
   * ...........
   * .+-----+...
   * .|.....|...
   * .|..+--X-+.
   * .|..|..|.|.
   * .|.-X--+.|.
   * .|..|....|.
   * .|.......|.
   * .o-------+.
   * ...........
   *
   * In the above example, the intersection closest to the central port is
   * reached after 8+5+5+2 = 20 steps by the first wire and 7+6+4+3 = 20 steps
   * by the second wire for a total of 20+20 = 40 steps.
   *
   * However, the top-right intersection is better: the first wire takes only
   * 8+5+2 = 15 and the second wire takes only 7+6+2 = 15, a total of
   * 15+15 = 30 steps.
   *
   * Here are the best steps for the extra examples from above:
   *
   * - R75,D30,R83,U83,L12,D49,R71,U7,L72
   * - U62,R66,U55,R34,D71,R55,D58,R83 = 610 steps
   * - R98,U47,R26,D63,R33,U87,L62,D20,R33,U53,R51
   * - U98,R91,D20,R16,D67,R40,U7,R15,U6,R7 = 410 steps
   *
   * What is the fewest combined steps the wires must take to reach an
   * intersection?
   */

  def minCrossingsOnIntersection(crossings1: Vector[Crossing], crossings2: Vector[Crossing]): Crossing =
    val intersections  = crossings1.map(_.pos).toSet.intersect(crossings2.map(_.pos).toSet).toVector
    val crossingCount1 = crossings1.filter(crossing => intersections.contains(crossing.pos)).toMap
    val crossingCount2 = crossings2.filter(crossing => intersections.contains(crossing.pos)).toMap

    intersections
      .map(pos => pos -> (crossingCount1(pos) + crossingCount2(pos) + 2))
      .sortWith(_.count < _.count)
      .head

  def solve2(description1: String, description2: String): Int =
    val crossings1 = wire(description1).zipWithIndex
    val crossings2 = wire(description2).zipWithIndex
    minCrossingsOnIntersection(crossings1, crossings2).count

  override lazy val answer2: Int = solve2(description1, description2)
