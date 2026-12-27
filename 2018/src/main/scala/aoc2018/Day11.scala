package aoc2018

import nmcb.*
import nmcb.pos.*

object Day11 extends AoC:

  /**
   * Part 1:
   *
   * You watch the Elves and their sleigh fade into the distance as they head
   * toward the North Pole.
   *
   * Actually, you're the one fading. The falling sensation returns.
   *
   * The low fuel warning light is illuminated on your wrist-mounted device.
   * Tapping it once causes it to project a hologram of the situation: a
   * 300x300 grid of fuel cells and their current power levels, some negative.
   * You're not sure what negative power means in the context of time travel,
   * but it can't be good.
   *
   * Each fuel cell has a coordinate ranging from 1 to 300 in both the X
   * (horizontal) and Y (vertical) direction. In X,Y notation, the top-left
   * cell is 1,1, and the top-right cell is 300,1.
   *
   * The interface lets you select any 3x3 square of fuel cells. To increase
   * your chances of getting to your destination, you decide to choose the 3x3
   * square with the largest total power.
   *
   * The power level in a given fuel cell can be found through the following
   * process:
   *
   * - Find the fuel cell's rack ID, which is its X coordinate plus 10.
   * - Begin with a power level of the rack ID times the Y coordinate.
   * - Increase the power level by the value of the grid serial number (your
   *   puzzle input).
   * - Set the power level to itself multiplied by the rack ID.
   * - Keep only the hundreds digit of the power level (so 12345 becomes 3;
   *   numbers with no hundreds digit become 0).
   * - Subtract 5 from the power level.
   *
   * For example, to find the power level of the fuel cell at 3,5 in a grid
   * with serial number 8:
   *
   * - The rack ID is 3 + 10 = 13.
   * - The power level starts at 13 * 5 = 65.
   * - Adding the serial number produces 65 + 8 = 73.
   * - Multiplying by the rack ID produces 73 * 13 = 949.
   * - The hundreds digit of 949 is 9.
   * - Subtracting 5 produces 9 - 5 = 4.
   *
   * So, the power level of this fuel cell is 4.
   *
   * Here are some more example power levels:
   *
   * - Fuel cell at  122,79, grid serial number 57: power level -5.
   * - Fuel cell at 217,196, grid serial number 39: power level  0.
   * - Fuel cell at 101,153, grid serial number 71: power level  4.
   *
   * Your goal is to find the 3x3 square which has the largest total power.
   * The square must be entirely within the 300x300 grid. Identify this square
   * using the X,Y coordinate of its top-left fuel cell. For example:
   *
   * For grid serial number 18, the largest total 3x3 square has a top-left
   * corner of 33,45 (with a total power of 29); these fuel cells appear in the
   * middle of this 5x5 region:
   *
   * -2  -4   4   4   4
   * -4   4   4   4  -5
   *  4   3   3   4  -4
   *  1   1   2   4  -3
   * -1   0   2  -5  -2
   *
   * For grid serial number 42, the largest 3x3 square's top-left is 21,61
   * (with a total power of 30); they are in the middle of this region:
   *
   * -3   4   2   2   2
   * -4   4   3   3   4
   * -5   3   3   4  -4
   *  4   3   3   4  -3
   *  3   3   3  -5  -1
   *
   * What is the X,Y coordinate of the top-left fuel cell of the 3x3 square
   * with the largest total power?
   */

  extension (cell: Pos)

    def rackId: Int =
      cell.x + 10

    def powerLevel: Int =
      var level = cell.rackId * cell.y
      level = level + 8561
      level = level * cell.rackId
      level = level.toString.dropRight(2).takeRight(1).toInt
      level - 5

    def asIdString(size: Int): String =
      s"${cell.x - size + 1},${cell.y - size + 1}"

  /**
   * Note:
   *
   * Given a value table i(x, y) a summed area table can be computed as:
   *
   * I(x, y) = i(x, y) + I(x-1, y) + I(x, y-1) - I(x-1, y-1)
   *
   * After which the sum of an area can be computed as:
   *
   * A(x0, y0, x1, y1) = I(x0, y0) + I(x1, y1) - I(x1, y0) - I(x0, y1)
   */

  /** (x, y) cells for a 1 to 300 grid */
  val cells: Seq[Pos] =
    for
      y <- 1 to 300
      x <- 1 to 300
    yield (x, y)

  /** power level value table, i.e. the i(x, y) value table for named cells */
  val grid: Map[Pos, Int] =
    cells.map(c => c -> c.powerLevel).toMap

  /** summed power level table, i.e. the summed area table I(x, y) for named grid */
  val table: Map[Pos, Int] =
    cells.foldLeft(Map.empty[Pos, Int].withDefaultValue(0)): (result, cell) =>
      result + (cell -> (grid(cell) + result(cell.w) + result(cell.n) - result(cell.nw)))

  type AreaState = (size: Int, cell: Pos, level: Int)

  /** the area sizes, cells and total power levels for named summed power level table and given area size */
  def area(size: Int): Iterator[AreaState] =
    for
      y <- (size to 300).iterator
      x <- (size to 300).iterator
    yield
      val cell  = (x, y)
      val total = table(cell) + table(cell + (-size, -size)) - table(cell + (-size, 0)) - table(cell + (0, -size))
      (size = size, cell = cell, level = total)

  extension (result: AreaState)
    def total: Int = result.level

  def solve1(): String =
    val (size, cell, _) = area(3).maxBy(_.total)
    cell.asIdString(size)

  override lazy val answer1: String = solve1()

  /**
   * Part 2:
   *
   * You discover a dial on the side of the device; it seems to let you select
   * a square of any size, not just 3x3. Sizes from 1x1 to 300x300 are
   * supported.
   *
   * Realizing this, you now must find the square of any size with the largest
   * total power. Identify this square by including its size as a third
   * parameter after the top-left coordinate: a 9x9 square with a top-left
   * corner of 3,5 is identified as 3,5,9.
   *
   * For example:
   *
   * - For grid serial number 18, the largest total square (with a total power
   *   of 113) is 16x16 and has a top-left corner of 90,269, so its identifier
   *   is 90,269,16.
   * - For grid serial number 42, the largest total square (with a total power
   *   of 119) is 12x12 and has a top-left corner of 232,251, so its identifier
   *   is 232,251,12.
   *
   * What is the X,Y,size identifier of the square with the largest total power?
   */

  def solve2(): String =
    val (size, cell, _) = (for size <- (1 to 300).iterator yield area(size)).flatten.maxBy(_.total)
    s"${cell.asIdString(size)},${size.toString}"

  override lazy val answer2: String = solve2()
