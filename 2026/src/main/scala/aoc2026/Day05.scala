package aoc2026

import nmcb.*
import nmcb.predef.*

import scala.annotation.tailrec

object Day05 extends AoC:

  /**
   * Part 1:
   *
   * A screen initially displays the value 0. The available buttons of a
   * fancy microwave (your puzzle input) might be any of the following,
   * where A and B are placeholders for numbers:
   *
   * - [A]: When pressed, appends A to the displayed value. (If the
   *   displayed value was 0, it is replaced with A instead.) So, if the
   *   screen currently shows 0, pushing [3] once would change the value
   *   to 3, and pushing it a second time would change the value to 33.
   * - [*A]: When pressed, multiplies the displayed value by A. If the screen
   *   currently shows 0, pushing [*11] once would leave the value as 0; if
   *   the screen currently shows 123, pushing [*11] would change the value
   *   to 1353.
   * - [/A]: When pressed, divides the displayed value by A, rounded down.
   *   If the screen currently shows 118, pushing [/7] would change the value
   *   to 16; pushing [/7] again would change the value to 2.
   * - [A->B]: When pressed, replaces all instances of A in the displayed
   *   value with B. If the screen currently shows 101, pushing [1->8] would
   *   change the value to 808. If the screen currently shows 0, pushing
   *   [0->8] would change the value to 8.
   * - [oct]: When pressed, replaces the displayed value with the digits of
   *   its octal representation. If the screen currently shows 123, pushing
   *   [oct] would change the value to 173; pushing [oct] a second time would
   *   change the value to 255.
   * - [bksp]: When pressed, removes the rightmost digit of the displayed
   *   value. (If the displayed value only had one digit, the value becomes
   *   0 instead.) If the screen currently shows 26, pushing [bksp] would
   *   change the value to 2; pushing [bksp] a second time would change
   *   the value to 0, and pushing [bksp] again would leave the value as 0.
   *
   * Rather than call you every time they want to cook something in
   * the microwave, the Elves would like to know every number that they can
   * reach with at most three button presses (starting from the screen
   * displaying 0).
   *
   * For example, suppose the fancy microwave had these buttons:
   *
   * [9] [*9] [/2] [1->9] [oct] [bksp]
   *
   * Starting from 0, you could obtain the following numbers with at most
   * three button presses (where each number is followed by an example
   * method to obtain it):
   *
   * 0: (no buttons pushed)
   * 1: [9][oct][bksp]
   * 2: [9][/2][/2]
   * 4: [9][/2]
   * 5: [9][oct][/2]
   * 8: [9][*9][bksp]
   * 9: [9]
   * 11: [9][oct]
   * 13: [9][oct][oct]
   * 36: [9][/2][*9]
   * 40: [9][*9][/2]
   * 49: [9][9][/2]
   * 81: [9][*9]
   * 89: [9][*9][1->9]
   * 99: [9][9]
   * 119: [9][oct][9]
   * 121: [9][*9][oct]
   * 143: [9][9][oct]
   * 729: [9][*9][*9]
   * 819: [9][*9][9]
   * 891: [9][9][*9]
   * 999: [9][9][9]
   *
   * The sum of all of these numbers (counting each distinct number
   * only once) is 4268.
   *
   * Considering just the buttons on the Elves' fancy microwave,
   * what is the sum of every number reachable in at most three
   * button presses?
   */

  sealed trait Button(val press: String => String)
  case class  Val(value: String)            extends Button(press = v => if v == "0" then value else v + value)
  case class  Mul(value: String)            extends Button(press = v => (v.toInt * value.toInt).toString)
  case class  Div(value: String)            extends Button(press = v => (v.toInt / value.toInt).toString)
  case class  Arr(lhs: String, rhs: String) extends Button(press = _.replace(lhs, rhs))
  case object Oct                           extends Button(press = _.toInt.toOctalString)
  case object Del                           extends Button(press = _.dropRight(1).toIntOption.getOrElse(0).toString)

  val buttons: Vector[Button] =
    input.split(' ').toVector.collect:
      case s"[bksp]"       => Del
      case s"[oct]"        => Oct
      case s"[*$value]"    => Mul(value)
      case s"[/$value]"    => Div(value)
      case s"[$lhs->$rhs]" => Arr(lhs, rhs)
      case s"[$value]"     => Val(value)

  extension (buttons: Vector[Button])

    def pressAll: Int =
      buttons.foldLeft("0")((v,b) => b.press(v)).toInt

    def possibleNumbers(maxPresses: Int): Set[Int] =
      buttons.possibleSeq(maxPresses).map(_.pressAll).toSet

  override lazy val answer1: Int = buttons.possibleNumbers(maxPresses = 3).sum

  /**
   * Part 2:
   *
   * We'd like to know every number they can make using the buttons on
   * the fancy microwave.
   *
   * Of course, even fancy microwaves have limits, regardless of what
   * the fancy salespeople want you to believe. In this case, the fancy
   * microwave's screen can only display at most four digits. As a safety
   * feature, if a button would cause the value displayed by the screen
   * to exceed four digits, that button instead does nothing.
   *
   * So, if the displayed value were 4096, pushing [*2] would change the
   * value to 8192. However, pushing [*2] while the screen shows 8192
   * would have no effect, leaving the displayed value as 8192.
   *
   * Consider the above example again. Starting from 0, you could obtain
   * many different numbers with any number of button presses. The sum
   * of every distinct number you could obtain is 35332647.
   *
   * What is the sum of every number reachable in any number of button presses?
   */

  extension (buttons: Vector[Button])

    def reachableNumbers(maxDigits: Int): Set[Int] =
      @tailrec
      def loop(todo: Set[String], result: Set[String]): Set[Int] =
        val next = todo.flatMap(number => buttons.map(_.press(number))).filterNot(_.length > maxDigits)
        if next == result then
          result.map(_.toInt)
        else
          loop(next, result ++ next)
      loop(Set("0"), Set("0"))

  override lazy val answer2: Int = buttons.reachableNumbers(maxDigits = 4).sum
