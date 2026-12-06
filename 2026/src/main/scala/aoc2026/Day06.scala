package aoc2026

import nmcb.*
import nmcb.predef.*
import nmcb.pos.*
import nmcb.Dijkstra.Result

import scala.Option.when
import scala.annotation.tailrec

object Day06 extends AoC:

  /**
   * Part 1:
   *
   * Visibility from the storms is so bad that you don't even notice
   * the towering control tower until you're almost right next to it.
   * Although there haven't been any planes in or out recently, an
   * entire delivery of pixie dust is still here from one of the last
   * planes that made it in. Since it's not a very safe substance to
   * handle, the Elves shoo you away while they transfer it to the train.
   *
   * Because no planes are flying, the airfield staff are taking this
   * opportunity to install a completely new airfield lighting system.
   * The lighting system is a large, square grid of lights; each light
   * is connected to the orthogonally (not diagonally) adjacent lights
   * by wires.
   *
   * There's just one problem: the lighting system is currently all tangled up,
   * and the Elves are having trouble untangling it. Fortunately, it comes with
   * an instruction manual (your puzzle input) which describes which lights are
   * connected to which other lights.
   *
   * For example, suppose you had the following instruction manual:
   *
   * 7-8
   * 6-9,8
   * 1-4,6
   * 5-7,6,2
   * 9-2,4
   * 3-1
   * 8-3
   *
   * Each line of text contains the ID of a light, a dash, and then a
   * comma-separated list of other light IDs that the first light is connected
   * to. So, the line 7-8 means "light 7 is connected to light 8", while the
   * line 5-7,6,2 means "light 5 is connected to light 7, light 6, and light 2"
   * (but says nothing about whether lights 7, 6, or 2 are connected with each
   * other). Connections aren't directional; 1-2 means the same thing as 2-1.
   *
   * Visually, the above example unfolds into the following shape:
   *
   * 4--9--2
   * |  |  |
   * 1--6--5
   * |  |  |
   * 3--8--7
   *
   * To begin, the Elves would like to know the ID of the light which is exactly
   * in the middle of the grid. In the above example, the ID of the light in the
   * middle of the grid is 6.
   *
   * Analyse the wire connections described in the instruction manual. What is
   * the ID of the light which is exactly in the middle of the grid?
   */

  type Id         = Int
  type Graph      = Map[Id, Set[Id]]
  type Lights     = (ids: Set[Id], graph: Graph, pathsFrom: PathsFrom)
  type DistanceTo = (Id, Int)
  type PathsFrom  = Map[Id, Result[Id]]
  type Position   = (id: Id, pos: Pos)

  extension (distanceTo: DistanceTo)
    def id: Id        = distanceTo._1
    def distance: Int = distanceTo._2

  lazy val lights: Lights =
    val graph: Graph =
      lines
        .toSet
        .flatMap:
          case s"$id-$tos" =>
            val wires = tos.split(',').map(to => (from = id.toInt, to = to.toInt)).toSet
            wires ++ wires.map(wire => (from = wire.to, to = wire.from))
        .groupMap(_.from)(_.to)

    val ids: Set[Id] =
      graph.keys.toSet

    val pathsFrom: PathsFrom =
      ids.map(id => id -> Dijkstra.runWithUnitDistances(id, graph)).toMap

    (ids, graph, pathsFrom)

  def solve1(lights: Lights): Id =
    lights.ids.map(id => id -> lights.pathsFrom(id).distancesTo.valuesIterator.max).minBy(_.distance).id

  override lazy val answer1: Int = solve1(lights)

  /**
   * Part 2:
   *
   * Based on your analysis, the Elves start to untangle the giant grid of
   * lights and wires. Directly connected lights are all the same distance
   * apart, and the wires neatly form squares with lights at the corners.
   * However, they quickly realize a new problem: they don't know the correct
   * orientation for the grid!
   *
   * Fortunately, the lighting system also comes with a method that can be
   * used to set up the grid in exactly the correct orientation by putting
   * the lights with IDs 1, 2, and 3 at specific coordinates:
   *
   * - The light with ID 1 goes at coordinates 47,30.
   * - The light with ID 2 goes at coordinates 29,59.
   * - The light with ID 3 goes at coordinates 56,35.
   *
   * After flipping and rotating the grid appropriately to line up those
   * lights at the necessary positions, the lighting system is correctly
   * oriented.
   *
   * In the above example, if you were to instead place the light with ID 1
   * at 11,20, place the light with ID 2 at 10,22, and place the light with
   * ID 3 at 12,20, then the light with ID 7 would end up at coordinates 12,22.
   * (This example uses much smaller coordinates for light IDs 1, 2, and 3
   * because it unfolds into a much smaller shape than your actual input.
   * Your actual input should use the three coordinates in the list above.)
   *
   * Once the lighting system is correctly positioned, what are the coordinates
   * of the light with ID 2026?
   */

  extension (lights: Lights)

    def toMatrix: Vector[Vector[Id]] =
      val Seq(c1, c2, c3, c4) = lights.graph.filter((_, ns) => ns.size == 2).keys.toSeq
      val nw: Id = c1
      val se: Id = Seq(c2, c3, c4).maxBy(id => lights.pathsFrom(nw).distancesTo(id))
      val Seq(ne: Id, sw: Id) = Seq(c2, c3, c4).filterNot(_ == se)

      def nextRow(current: Vector[Id], visited: Set[Id]): Vector[Id] =
        @tailrec
        def loop(index: Int = 0, visited: Set[Id] = visited, result: Vector[Id] = Vector.empty): Vector[Id] =
          if index == current.size then
            result
          else
            val from      = current(index)
            val distance1 = lights.pathsFrom(from).distancesTo.filter(_.distance == 1).keys
            val next      = distance1.filterNot(visited.contains).head
            loop(index + 1, visited + next, result :+ next)
        loop()

      @tailrec
      def loop(todo: Set[Id], result: Vector[Vector[Id]], visited: Set[Id]): Vector[Vector[Id]] =
        if todo.isEmpty then
          result
        else
          val next = nextRow(result.last, visited)
          loop(todo -- next, result :+ next, visited ++ next)

      val row = lights.pathsFrom(nw).pathTo(ne).foldLeft(Vector(nw))(_ :+ _.to)
      loop(lights.ids -- row, Vector(row), row.toSet)

  def solve2(lights: Lights, fixed: Seq[Position], requested: Id): String =
    val grid   = lights.toMatrix.toGrid
    val result = Vector[Grid[Id] => Grid[Id]](identity, _.rotateCW, _.flipX, _.flipY)
        .possibleSeq(8)
        .map: transform =>
          val transformed = transform.foldLeft(grid)((g, t) => t(g))
          val lights      = transformed.elements.toMap.map(_.swap)
          val delta       = fixed.head.pos - lights(fixed.head.id)
          val transposed  = lights.map((l, p) => l -> (p + delta))
          when(fixed.forall(light => transposed(light.id) == light.pos))(transposed(requested))
        .findFirst(_.isDefined)
        .get
    s"${result.x},${result.y}"

  val fixedInput: Seq[Position] = Seq(
    (id = 1, pos = (x = 47, y = 30)),
    (id = 2, pos = (x = 29, y = 59)),
    (id = 3, pos = (x = 56, y = 35)),
  )

  override lazy val answer2: String = solve2(lights, fixedInput, 2026)
