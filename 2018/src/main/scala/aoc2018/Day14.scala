package aoc2018

import nmcb.*

object Day14 extends AoC:

  val puzzle = 635041

  /**
   * Creates recipes until `done` holds for the scores created so far, tested after every added score.
   *
   * The scores are kept in a growing array instead of an immutable vector, as we need millions of them.
   *
   * @return the scores and the number of scores created
   */
  private inline def bake(inline done: (Array[Byte], Int) => Boolean): (scores: Array[Byte], size: Int) =
    var scores   = new Array[Byte](1024)
    var size     = 2
    var elf1     = 0
    var elf2     = 1
    var finished = false
    scores(0) = 3
    scores(1) = 7

    while !finished do
      if size + 2 > scores.length then scores = java.util.Arrays.copyOf(scores, scores.length * 2)
      val score1 = scores(elf1)
      val score2 = scores(elf2)
      val sum    = score1 + score2
      if sum >= 10 then
        scores(size) = 1
        size += 1
        finished = done(scores, size)
      if !finished then
        scores(size) = (sum % 10).toByte
        size += 1
        finished = done(scores, size)
      elf1 = (elf1 + score1 + 1) % size
      elf2 = (elf2 + score2 + 1) % size

    (scores = scores, size = size)

  def solve1(input: Int): Int =
    val (scores, _) = bake((_, size) => size >= input + 10)
    scores.slice(input, input + 10).mkString.toInt

  def solve2(input: Int): Int =

    val digits = input.toString.map(_.asDigit.toByte).toArray

    /** whether the last scores equal the digits */
    def found(scores: Array[Byte], size: Int): Boolean =
      val offset = size - digits.length
      offset >= 0 && {
        var i = digits.length - 1
        while i >= 0 && scores(offset + i) == digits(i) do i -= 1
        i < 0
      }

    val (_, size) = bake(found)
    size - digits.length

  override lazy val answer1: Int = solve1(puzzle)
  override lazy val answer2: Int = solve2(puzzle)
