package aoc2015

import nmcb.*
import nmcb.pos.*

import scala.annotation.tailrec

object Day18 extends AoC:

  /**
   * Part 1:
   *
   * After the million lights incident, the fire code has gotten stricter: now,
   * at most ten thousand lights are allowed. You arrange them in a 100x100
   * grid.
   *
   * Never one to let you down, Santa again mails you instructions on the ideal
   * lighting configuration. With so few lights, he says, you'll have to resort
   * to animation.
   *
   * Start by setting your lights to the included initial configuration (your
   * puzzle input). A # means "on", and a . means "off".
   *
   * Then, animate your grid in steps, where each step decides the next
   * configuration based on the current one. Each light's next state (either on
   * or off) depends on its current state and the current states of the eight
   * lights adjacent to it (including diagonals). Lights on the edge of the grid
   * might have fewer than eight neighbours; the missing ones always count as
   * "off".
   *
   * For example, in a simplified 6x6 grid, the light marked A has the neighbours
   * numbered 1 through 8, and the light marked B, which is on an edge, only has
   * the neighbours marked 1 through 5:
   *
   * 1B5...
   * 234...
   * ......
   * ..123.
   * ..8A4.
   * ..765.
   *
   * The state a light should have next is based on its current state (on or off)
   * plus the number of neighbours that are on:
   *
   * - A light which is on stays on when 2 or 3 neighbours are on, and turns off
   *   otherwise.
   * - A light which is off turns on if exactly 3 neighbours are on, and stays
   *   off otherwise.
   *
   * All of the lights update simultaneously; they all consider the same current
   * state before moving to the next.
   *
   * Here's a few steps from an example configuration of another 6x6 grid:
   *
   * Initial state:
   *
   * .#.#.#
   * ...##.
   * #....#
   * ..#...
   * #.#..#
   * ####..
   *
   * After 1 step:
   *
   * ..##..
   * ..##.#
   * ...##.
   * ......
   * #.....
   * #.##..
   *
   * After 2 steps:
   *
   * ..###.
   * ......
   * ..###.
   * ......
   * .#....
   * .#....
   *
   * After 3 steps:
   *
   * ...#..
   * ......
   * ...#..
   * ..##..
   * ......
   * ......
   *
   * After 4 steps:
   *
   * ......
   * ......
   * ..##..
   * ..##..
   * ......
   * ......
   *
   * After 4 steps, this example has four lights on.
   *
   * In your grid of 100x100 lights, given your initial configuration, how many
   * lights are on after 100 steps?
   */

  type Light = Char
  val on: Light  = '#'
  val off: Light = '.'
  
  extension (l: Light) 

    def isOn:  Boolean = l == on
    def isOff: Boolean = l == off

    def nextState(neighboursOn: Int): Light =
      if isOn then
        if neighboursOn == 2 || neighboursOn == 3 then on else off
      else
        if neighboursOn == 3 then on else off
  

  /** encapsulates the animation of a light configuration */
  case class Lights(grid: Grid[Light], overlay: Set[Pos] = Set.empty):

    def withOverlay(on: Pos*): Lights =
      copy(overlay = Set.from(on))

    def count: Int =
      grid.positions.foldLeft(0): (result, p) =>
        if light(p).isOn then result + 1 else result

    def light(p: Pos): Light =
      if overlay.contains(p) then on else grid.get(p)

    def neighbours(p: Pos): Vector[Light] =
      p.adjoint8.toVector.filter(grid.within).map(light)

    def next: Lights =
      copy(
        grid = grid.mapElement: (p, l) =>
          val neighboursOn = neighbours(p).count(_.isOn)
          light(p).nextState(neighboursOn)
      )

    @tailrec
    final def animate(steps: Int, lights: Lights = this): Lights =
      if steps <= 0 then lights else animate(steps = steps - 1, lights = lights.next)

  val lights: Lights = Lights(Grid.fromLines(lines))

  import lights.grid.*

  override lazy val answer1: Int = lights.animate(100).count

  /**
   * Part 2:
   *
   * You flip the instructions over; Santa goes on to point out that this is
   * all just an implementation of Conway's Game of Life. At least, it was,
   * until you notice that something's wrong with the grid of lights you
   * bought: four lights, one in each corner, are stuck on and can't be turned
   * off. The example above will actually run like this:
   *
   * Initial state:
   *
   * ##.#.#
   * ...##.
   * #....#
   * ..#...
   * #.#..#
   * ####.#
   *
   * After 1 step:
   *
   * #.##.#
   * ####.#
   * ...##.
   * ......
   * #...#.
   * #.####
   *
   * After 2 steps:
   *
   * #..#.#
   * #....#
   * .#.##.
   * ...##.
   * .#..##
   * ##.###
   *
   * After 3 steps:
   *
   * #...##
   * ####.#
   * ..##.#
   * ......
   * ##....
   * ####.#
   *
   * After 4 steps:
   *
   * #.####
   * #....#
   * ...#..
   * .##...
   * #.....
   * #.#..#
   *
   * After 5 steps:
   *
   * ##.###
   * .##..#
   * .##...
   * .##...
   * #.#...
   * ##...#
   *
   * After 5 steps, this example now has 17 lights on.
   *
   * In your grid of 100x100 lights, given your initial configuration, but with
   * the four corners always in the on state, how many lights are on after 100
   * steps?
   */

  override lazy val answer2: Int = lights.withOverlay(leftUpper, leftBottom, rightUpper, rightBottom).animate(100).count
