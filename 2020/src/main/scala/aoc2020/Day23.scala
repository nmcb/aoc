package aoc2020

import nmcb.*
import scala.annotation.tailrec

object Day23 extends AoC:

  /** successor array: next(label) is the label of the cup clockwise from `label` */
  def play(digits: Vector[Int], size: Int, moves: Int): Array[Int] =
    val labels = (digits ++ (digits.size + 1 to size)).toArray
    val next   = Array.ofDim[Int](size + 1)
    for i <- labels.indices do next(labels(i)) = labels((i + 1) % labels.length)

    var current = labels(0)
    var step    = 0
    while step < moves do
      val a = next(current)
      val b = next(a)
      val c = next(b)
      next(current) = next(c)

      var target = if current == 1 then size else current - 1
      while target == a || target == b || target == c do
        target = if target == 1 then size else target - 1

      next(c)      = next(target)
      next(target) = a
      current      = next(current)
      step += 1
    next

  def solve1(digits: Vector[Int]): Long =
    val next = play(digits, digits.size, 100)

    @tailrec
    def loop(cup: Int, seq: String): Long =
      if cup == 1 then seq.toLong else loop(next(cup), seq + cup)

    loop(next(1), "")

  def solve2(digits: Vector[Int]): Long =
    val next = play(digits, 1000000, 10000000)
    val (a, b) = (next(1), next(next(1)))
    a.toLong * b.toLong

  val digits: Vector[Int] = "193467258".trim.map(_.asDigit).toVector

  override lazy val answer1: Long = solve1(digits)
  override lazy val answer2: Long = solve2(digits)
