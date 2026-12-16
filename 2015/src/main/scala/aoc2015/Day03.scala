package aoc2015

import nmcb.*
import nmcb.pos.*

object Day03 extends AoC:

  /**
   * Part 1:
   *
   * Santa is delivering presents to an infinite two-dimensional grid of
   * houses.
   *
   * He begins by delivering a present to the house at his starting location,
   * and then an elf at the North Pole calls him via radio and tells him where
   * to move next. Moves are always exactly one house to the north (^), south
   * (v), east (>), or west (<). After each move, he delivers another present
   * to the house at his new location.
   *
   * However, the elf back at the north pole has had a little too much eggnog,
   * and so his directions are a little off, and Santa ends up visiting some
   * houses more than once.
   *
   * For example:
   *
   * - > delivers presents to 2 houses: one at the starting location, and one
   *   to the east.
   * - ^>v< delivers presents to 4 houses in a square, including twice to the
   *   house at his starting/ending location.
   * - ^v^v^v^v^v delivers a bunch of presents to some very lucky children at
   *   only 2 houses.
   *
   * How many houses receive at least one present?
   */

  type Deliveries = Map[Pos, Int]

  extension (d: Deliveries) def add(pos: Pos): Deliveries =
    d.updatedWith(pos)(_.orElse(Some(0)).map(_ + 1))

  object Deliveries:

    def init: Deliveries =
      Map().add(Pos.origin)

  type Command = Char

  case class Area(start: Pos = Pos.origin, deliveries: Deliveries = Deliveries.init):

    private def moveToAndDeliver(loc: Pos): Area =
      copy(start = loc, deliveries = deliveries.add(loc))

    infix def next(command: Command): Area =
      command match
        case '>' => moveToAndDeliver((x = start.x + 1, y = start.y))
        case '<' => moveToAndDeliver((x = start.x - 1, y = start.y))
        case '^' => moveToAndDeliver((x = start.x, y = start.y + 1))
        case 'v' => moveToAndDeliver((x = start.x, y = start.y - 1))


  object Area:

    def init: Area =
      Area(start = Pos.origin, deliveries = Deliveries.init)

  def solve1(commands: Vector[Command]): Int =
    commands.foldLeft(Area.init)(_ next _).deliveries.values.size

  override lazy val answer1: Int = solve1(input.toVector)

  /**
   * Part 2:
   *
   * The next year, to speed up the process, Santa creates a robot version of
   * himself, Robo-Santa, to deliver presents with him.
   *
   * Santa and Robo-Santa start at the same location (delivering two presents
   * to the same starting house), then take turns moving based on instructions
   * from the elf, who is eggnoggedly reading from the same script as the
   * previous year.
   *
   * For example:
   *
   * - ^v delivers presents to 3 houses, because Santa goes north, and then
   *   Robo-Santa goes south.
   * - ^>v< now delivers presents to 3 houses, and Santa and Robo-Santa end
   *   up back where they started.
   * - ^v^v^v^v^v now delivers presents to 11 houses, with Santa going one
   *   direction and Robo-Santa going the other.
   *
   * This year, how many houses receive at least one present?
   */

  def solve2(commands: Vector[Command]): Int =
    val (robot, santa) = commands.zipWithIndex.foldLeft((Area.init, Area.init)):
      case ((robot, santa), (command, index)) =>
        if index % 2 != 0 then (robot next command, santa) else (robot, santa next command)
    (robot.deliveries ++ santa.deliveries).values.size

  override lazy val answer2: Int = solve2(input.toVector)
