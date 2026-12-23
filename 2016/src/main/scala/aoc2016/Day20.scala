package aoc2016

import nmcb.*

object Day20 extends AoC:

  /**
   * Part 1:
   *
   * You'd like to set up a small hidden computer here so you can use it to get
   * back into the network later. However, the corporate firewall only allows
   * communication with certain external IP addresses.
   *
   * You've retrieved the list of blocked IPs from the firewall, but the list
   * seems to be messy and poorly maintained, and it's not clear which IPs are
   * allowed. Also, rather than being written in dot-decimal notation, they are
   * written as plain 32-bit integers, which can have any value from 0 through
   * 4294967295, inclusive.
   *
   * For example, suppose only the values 0 through 9 were valid, and that you
   * retrieved the following blacklist:
   *
   * 5-8
   * 0-2
   * 4-7
   *
   * The blacklist specifies ranges of IPs (inclusive of both the start and end
   * value) that are not allowed. Then, the only IPs that this firewall allows
   * are 3 and 9, since those are the only numbers not in any range.
   *
   * Given the list of blocked IPs you retrieved from the firewall (your puzzle
   * input), what is the lowest-valued IP that is not blocked?
   */

  type IP = Long

  object IP:
    val MinValue: IP = 0L
    val MaxValue: IP = 4294967295L

  case class Range(min: IP, max: IP):

    def size: Long =
      max - min + 1

    infix def -(that: Range): Set[Range] =
      if that.min <= min && max <= that.max then
        // this   = ..#############..
        // that   = #################
        // result = .................
        Set.empty
      else if min < that.min && that.max < max then
        // this   = ..#############..
        // that   = ....########.....
        // result = ..##........##...
        Set(Range(min, that.min - 1), Range(that.max + 1, max))
      else if min <= that.max && that.max < max then
        // this   = ......########..
        // that   = ....########.....
        // result = ............##...
        Set(Range(that.max + 1, max))
      else if min < that.min && that.min <= max then
        // this   = ....###########..
        // that   = ..##########.....
        // result = ..##.............
        Set(Range(min, that.min - 1))
      else
        // this   = ....####.........
        // that   = .........###.....
        // result = ....####.........
        Set(this)

  object Ranges:

    val all: Set[Range] =
      Set(Range(IP.MinValue, IP.MaxValue))

  val blacklist: Vector[Range] = lines.collect:
    case s"$from-$to" => Range(from.toLong, to.toLong)


  def remaining(blacklist: Vector[Range]): Set[Range] =
    blacklist
      .foldLeft(Ranges.all): (result, blocked) =>
        result.flatMap: open =>
          open - blocked

  override lazy val answer1: IP   = remaining(blacklist).minBy(_.min).min

  /**
   * Part 2:
   *
   * How many IPs are allowed by the blacklist?
   */

  override lazy val answer2: Long = remaining(blacklist).foldLeft(0L)(_ + _.size)
