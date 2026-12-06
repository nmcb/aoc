package aoc2026

import nmcb.*
import nmcb.predef.*
import nmcb.pos.*

import scala.Option.when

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
  type Position   = (id: Id, pos: Pos)

  lazy val graph: Graph =
      lines
        .toSet
        .flatMap:
          case s"$from-$tos" =>
            val fromTo = tos.split(',').map(to => (from = from.toInt, to = to.toInt)).toSet
            val toFrom = fromTo.map(wire => (from = wire.to, to = wire.from))
            fromTo ++ toFrom
        .groupMap(_.from)(_.to)

  def solve1(graph: Graph): Id =
    val grid = Grid.fromGraph(graph)
    val centerX = grid.sizeX / 2
    val centerY = grid.sizeY / 2
    grid.peek(centerX, centerY)

  override lazy val answer1: Int = solve1(graph)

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

  def solve2(graph: Graph, fixed: Seq[Position], requested: Id): String =
    val grid   = Grid.fromGraph(graph)
    val result = Vector[Grid[Id] => Grid[Id]](identity, _.rotateCW, _.flipX, _.flipY)
        .possibleSeq(8)
        .map: transformations =>
          val transformed = transformations.foldLeft(identity[Grid[Id]])(_ andThen _)(grid)
          val lights      = transformed.elements.toMap.map(_.swap)
          val delta       = fixed.head.pos - lights(fixed.head.id)
          val transposed  = lights.map((id, position) => id -> (position + delta))
          when(fixed.forall(light => transposed(light.id) == light.pos))(transposed(requested))
        .findFirst(_.isDefined)
        .get
    s"${result.x},${result.y}"

  val fixedInput: Seq[Position] = Seq(
    (id = 1, pos = (x = 47, y = 30)),
    (id = 2, pos = (x = 29, y = 59)),
    (id = 3, pos = (x = 56, y = 35)),
  )

  override lazy val answer2: String = solve2(graph, fixedInput, 2026)
