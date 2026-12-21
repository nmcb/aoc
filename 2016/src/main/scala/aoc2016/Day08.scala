package aoc2016

import nmcb.*

object Day08 extends AoC:

  /**
   * Part 1:
   *
   * You come across a door implementing what you can only assume is an
   * implementation of two-factor authentication after a long game of
   * requirements telephone.
   *
   * To get past the door, you first swipe a keycard (no problem; there was one
   * on a nearby desk). Then, it displays a code on a little screen, and you
   * type that code on a keypad. Then, presumably, the door unlocks.
   *
   * Unfortunately, the screen has been smashed. After a few minutes, you've
   * taken everything apart and figured out how it works. Now you just have to
   * work out what the screen would have displayed.
   *
   * The magnetic strip on the card you swiped encodes a series of instructions
   * for the screen; these instructions are your puzzle input. The screen is 50
   * pixels wide and 6 pixels tall, all of which start off, and is capable of
   * three somewhat peculiar operations:
   *
   * - rect AxB turns on all of the pixels in a rectangle at the top-left of
   *   the screen which is A wide and B tall.
   * - rotate row y=A by B shifts all of the pixels in row A (0 is the top
   *   row) right by B pixels. Pixels that would fall off the right end appear
   *   at the left end of the row.
   * - rotate column x=A by B shifts all of the pixels in column A (0 is the
   *   left column) down by B pixels. Pixels that would fall off the bottom
   *   appear at the top of the column.
   *
   * For example, here is a simple sequence on a smaller screen:
   *
   * rect 3x2 creates a small rectangle in the top-left corner:
   *
   * ###....
   * ###....
   * .......
   *
   * rotate column x=1 by 1 rotates the second column down by one pixel:
   *
   * #.#....
   * ###....
   * .#.....
   *
   * rotate row y=0 by 4 rotates the top row right by four pixels:
   *
   * ....#.#
   * ###....
   * .#.....
   *
   * rotate column x=1 by 1 again rotates the second column down by one
   * pixel, causing the bottom pixel to wrap back to the top:
   *
   * .#..#.#
   * #.#....
   * .#.....
   *
   * As you can see, this display technology is extremely powerful, and
   * will soon dominate the tiny-code-displaying-screen market. That's
   * what the advertisement on the back of the display tries to convince
   * you, anyway.
   *
   * There seems to be an intermediate check of the voltage used by the
   * display: after you swipe your card, if the screen did work, how many
   * pixels should be lit?
   */

  enum Operation:
    case Rectangle(sizeX: Int, sizeY: Int)
    case RotateCol(index: Int, by: Int)
    case RotateRow(index: Int, by: Int)

  import Operation.*

  object Operation:
    def fromString(s: String): Operation =
      s match
        case s"rect ${sizeX}x${sizeY}"        => Rectangle(sizeX = sizeX.toInt, sizeY = sizeY.toInt)
        case s"rotate column x=$index by $by" => RotateCol(index = index.toInt, by = by.toInt)
        case s"rotate row y=$index by $by"    => RotateRow(index = index.toInt, by = by.toInt)

  val operations: Vector[Operation] = lines.map(Operation.fromString)

  type Screen = Vector[Vector[Char]]

  object Screen:

    val empty: Screen =
      Vector.fill(6, 50)('.')


  extension (screen: Vector[Vector[Char]])

    def sizeX: Int = screen.head.size
    def sizeY: Int = screen.size

    def countLit: Int =
      screen.map(_.count(_ == '#')).sum

    def rectangle(sizeX: Int, sizeY: Int): Screen =
      val (top, bottom) = screen.splitAt(sizeY)
      val updated = top.map(row => Vector.fill(sizeX)('#') :++ row.drop(sizeX))
      updated :++ bottom

    def shiftRow(index: Int, by: Int): Screen =
      val (top, bottom) = screen.splitAt(index)
      val (row, rest)   = bottom.splitAt(1)
      val shifted       = Iterator.continually(row.head).flatten.slice(sizeX - by, 2 * sizeX - by).toVector
      top :+ shifted :++ rest

    infix def process(op: Operation): Screen =
      op match
        case Rectangle(sizeX, sizeY) => rectangle(sizeX, sizeY)
        case RotateRow(index, by)    => shiftRow(index, by)
        case RotateCol(index, by)    => screen.transpose.shiftRow(index, by).transpose

  override lazy val answer1: Int = operations.foldLeft(Screen.empty)(_ process _).countLit

  /**
   * Part 2:
   *
   * You notice that the screen is only capable of displaying capital letters;
   * in the font it uses, each letter is 5 pixels wide and 6 tall.
   *
   * After you swipe your card, what code is the screen trying to display?
   */

  extension (screen: Screen)

    def asString: String =
      screen.map(_.mkString).mkString("\n")

  override lazy val answer2: String = "\n" + operations.foldLeft(Screen.empty)(_ process _).asString
