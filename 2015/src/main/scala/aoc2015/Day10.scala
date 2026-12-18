package aoc2015

import nmcb.*
import nmcb.predef.*

object Day10 extends AoC:

  /**
   * Part 1:
   *
   * Today, the Elves are playing a game called look-and-say. They take turns
   * making sequences by reading aloud the previous sequence and using that
   * reading as the next sequence. For example, 211 is read as "one two, two
   * ones", which becomes 1221 (1 2, 2 1s).
   *
   * Look-and-say sequences are generated iteratively, using the previous
   * value as input for the next step. For each step, take the previous value,
   * and replace each run of digits (like 111) with the number of digits (3)
   * followed by the digit itself (1).
   *
   * For example:
   *
   * - 1 becomes 11 (1 copy of digit 1).
   * - 11 becomes 21 (2 copies of digit 1).
   * - 21 becomes 1211 (one 2 followed by one 1).
   * - 1211 becomes 111221 (one 1, one 2, and two 1s).
   * - 111221 becomes 312211 (three 1s, two 2s, and one 1).
   *
   * Starting with the digits in your puzzle input, apply this process 40 times.
   *
   * What is the length of the result?
   */

  override lazy val input: String = "1113222113"

  def lookAndSay(number: String): String =
    val result = new StringBuilder
    var index  = 0
    while index < number.length do
      val char   = number(index)
      val length = 1 + number.segmentLength(_ == char, index + 1)
      result.append(length).append(char)
      index += length
    result.toString

  def solve(s: String, times: Int): Int =
    Iterator.iterate(s)(lookAndSay).nth(times).length

  override lazy val answer1: Int = solve(input, 40)

  /**
   * Part 2:
   *
   * Neat, right? You might also enjoy hearing John Conway talking about
   * this sequence (that's Conway of Conway's Game of Life fame).
   *
   * Now, starting again with the digits in your puzzle input, apply this
   * process 50 times.
   *
   * What is the length of the new result?
   */

  override lazy val answer2: Int = solve(input, 50)
