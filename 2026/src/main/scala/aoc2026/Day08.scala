package aoc2026

import nmcb.*
import nmcb.pos.*
import nmcb.predef.*

import scala.CanEqual.derived
import scala.annotation.tailrec

object Day08 extends AoC:

//  val seed   = "abcde"
//  val start  = 60
//  val length = 8

  val seed = "kjfvqbtp"
  val start = 1506
  val length = 16

  def extend(seed: String, start: Int, length: Int): String =
    @tailrec
    def loop(index: Int, size: Int, result: String): String =
      if index == start then
        result.substring(index - 1, index + length - 1)
      else
        loop(index + 1, size + 1, result + result.substring(index, index + size).reverse)
    loop(0, 1, seed)


  override lazy val answer1: String = extend(seed, start, length)

  override lazy val answer2: String = "XXX"

