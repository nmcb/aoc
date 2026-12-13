package aoc2016

import nmcb.*
import nmcb.predef.*

import java.security.MessageDigest
import scala.collection.Iterator.from
import scala.collection.parallel.CollectionConverters.*
import scala.util.matching.UnanchoredRegex

object Day14 extends AoC:

  val Three: UnanchoredRegex = "(.)\\1{2}".r.unanchored
  val Five: UnanchoredRegex  = "(.)\\1{4}".r.unanchored

  def hash(string: String): String =
    MessageDigest.getInstance("MD5").digest(string.getBytes).toHexString

  def solve(saltedHash: Int => String): Int =

    def check(window: Seq[(String, Int)]): Boolean =
      window.head match
        case (Three(t), _) =>
          window.tail.exists:
            case (Five(f), _) if f == t => true
            case _                      => false
        case _                          => false

    // hashes are computed in parallel batches, the order of the indices is kept
    from(0)
      .grouped(1000)
      .flatMap(_.toVector.par.map(saltedHash).seq)
      .zipWithIndex
      .sliding(1 + 1000)
      .filter(check)
      .nth(63)
      .head
      .index

  val puzzle = "zpqevtbw"

  private val HexChars: Array[Byte] = "0123456789abcdef".getBytes

  /** hashes 1 + `times`, working on bytes to prevent converting to and from strings every round */
  def stretched(string: String, times: Int): String =
    val md5    = MessageDigest.getInstance("MD5")
    val digest = new Array[Byte](16)
    val hex    = new Array[Byte](32)
    md5.update(string.getBytes)
    md5.digest(digest, 0, 16)
    var round = 0
    while round < times do
      var i = 0
      while i < 16 do
        val b = digest(i)
        hex(2 * i)     = HexChars((b >> 4) & 0x0F)
        hex(2 * i + 1) = HexChars(b & 0x0F)
        i += 1
      md5.update(hex)
      md5.digest(digest, 0, 16)
      round += 1
    digest.toHexString

  override lazy val answer1: Int = solve(index => hash(s"$puzzle$index"))
  override lazy val answer2: Int = solve(index => stretched(s"$puzzle$index", 2016))
