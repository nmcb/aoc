package aoc2017

import nmcb.*

object Day11 extends AoC:

  /**
   * Part 1:
   *
   * Crossing the bridge, you've barely reached the other side of the stream
   * when a program comes up to you, clearly in distress. "It's my child
   * process," she says, "he's gotten lost in an infinite grid!"
   *
   * Fortunately for her, you have plenty of experience with infinite grids.
   *
   * Unfortunately for you, it's a hex grid.
   *
   * The hexagons ("hexes") in this grid are aligned such that adjacent hexes
   * can be found to the north, northeast, southeast, south, southwest, and
   * northwest:
   *
   *   \ n  /
   * nw +--+ ne
   *   /    \
   * -+      +-
   *   \    /
   * sw +--+ se
   *   / s  \
   *
   * You have the path the child process took. Starting where he started, you
   * need to determine the fewest number of steps required to reach him. (A
   * "step" means to move from the hex you are in to any adjacent hex.)
   *
   * For example:
   *
   * - ne,ne,ne is 3 steps away.
   * - ne,ne,sw,sw is 0 steps away (back where you started).
   * - ne,ne,s,s is 2 steps away (se,se).
   * - se,sw,se,sw,sw is 3 steps away (s,s,sw).
   */

  /**
   * We employ a Cube Coordinate system.
   *
   * @see https://www.redblobgames.com/grids/hexagons/
   */
  enum Dir derives CanEqual:
    case N
    case NE
    case SE
    case S
    case SW
    case NW

  import Dir.*

  case class Hex(x: Int, y: Int, z: Int):
    assert(x + y + z == 0)

    infix def move(dir: Dir): Hex =
      dir match
        case N  => Hex(x = x    , y = y - 1, z = z + 1)
        case NE => Hex(x = x + 1, y = y - 1, z = z    )
        case SE => Hex(x = x + 1, y = y    , z = z - 1)
        case S  => Hex(x = x    , y = y + 1, z = z - 1)
        case SW => Hex(x = x - 1, y = y + 1, z = z    )
        case NW => Hex(x = x - 1, y = y    , z = z + 1)

    infix def manhattanDistance(hex: Hex): Int =
      val dx = (x - hex.x).abs
      val dy = (y - hex.y).abs
      val dz = (z - hex.z).abs
      (dx + dy + dz) / 2

  val zero: Hex         = Hex(0, 0, 0)
  val path: Vector[Dir] = input.split(",").map(d => Dir.valueOf(d.toUpperCase)).toVector

  override lazy val answer1: Int = path.foldLeft(zero)(_ move _) manhattanDistance zero

  /**
   * Part 2:
   *
   * How many steps away is the furthest he ever got from his starting position?
   */
  override lazy val answer2: Int = path.scanLeft(zero)(_ move _).map(_ manhattanDistance zero).max
