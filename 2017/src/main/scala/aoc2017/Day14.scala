package aoc2017

import nmcb.*
import nmcb.pos.*

import Day10.KnotHash

import scala.annotation.tailrec

object Day14 extends AoC:

  /**
   * Part 1:
   *
   * Suddenly, a scheduled job activates the system's disk defragmenter. Were
   * the situation different, you might sit and watch it for a while, but
   * today, you just don't have that kind of time. It's soaking up valuable
   * system resources that are needed elsewhere, and so the only option is to
   * help it finish its task as soon as possible.
   *
   * The disk in question consists of a 128x128 grid; each square of the grid
   * is either free or used. On this disk, the state of the grid is tracked by
   * the bits in a sequence of knot hashes.
   *
   * A total of 128 knot hashes are calculated, each corresponding to a single
   * row in the grid; each hash contains 128 bits which correspond to
   * individual grid squares. Each bit of a hash indicates whether that square
   * is free (0) or used (1).
   *
   * The hash inputs are a key string (your puzzle input), a dash, and a number
   * from 0 to 127 corresponding to the row. For example, if your key string
   * were flqrgnkx, then the first row would be given by the bits of the knot
   * hash of flqrgnkx-0, the second row from the bits of the knot hash of
   * flqrgnkx-1, and so on until the last row, flqrgnkx-127.
   *
   * The output of a knot hash is traditionally represented by 32 hexadecimal
   * digits; each of these digits correspond to 4 bits, for a total of
   * 4 * 32 = 128 bits. To convert to bits, turn each hexadecimal digit to its
   * equivalent binary value, high-bit first: 0 becomes 0000, 1 becomes 0001,
   * e becomes 1110, f becomes 1111, and so on; a hash that begins with
   * a0c2017... in hexadecimal would begin with
   * 10100000110000100000000101110000... in binary.
   *
   * Continuing this process, the first 8 rows and columns for key flqrgnkx
   * appear as follows, using # to denote used squares, and . to denote free
   * ones:
   *
   * ##.#.#..-->
   * .#.#.#.#
   * ....#.#.
   * #.#.##.#
   * .##.#...
   * ##..#..#
   * .#...#..
   * ##.#.##.-->
   * |      |
   * V      V
   *
   * In this example, 8108 squares are used across the entire 128x128 grid.
   *
   * Given your actual key string, how many squares are used?
   */
  
  type Graph[N] = Map[N, Set[N]]

  extension (knot: KnotHash)

    def toBinary: Vector[Int] =
      knot
        .denseHash
        .flatMap: bin =>
          Vector(bin >> 4 & 0x0f, bin & 0x0f)
        .foldLeft(Vector.empty[Int]): (result, bin) =>
          result ++ Vector(bin >> 3 & 0x01, bin >> 2 & 0x01, bin >> 1 & 0x01, bin >> 0 & 0x01)

    def toBinaryString: String =
      knot.toBinary.mkString("")

  val hashes: IndexedSeq[String] =
    for i <- 0 until 128 yield KnotHash.computeSalted(s"uugsqrei-$i", runs = 64).toBinaryString

  extension (pos: Pos)

    def adjacent4: Set[Pos] =
      pos.adjoint4.filter(p => p.x >= 0 && p.x < 128 && p.y >= 0 && p.y < 128)

  val used: Set[Pos] =
    hashes
      .map(_.zipWithIndex)
      .zipWithIndex
      .foldLeft(Set.empty[Pos]):
        case (result, (row, y)) =>
          row.foldLeft(result):
            case (result, (square, x)) =>
              if square == '1' then result + Pos.of(x, y) else result

  override lazy val answer1: Int = hashes.mkString("").count(_ == '1')

  /**
   * Part 2:
   *
   * Now, all the defragmenter needs to know is the number of regions. A
   * region is a group of used squares that are all adjacent, not including
   * diagonals. Every used square is in exactly one region: lone used squares
   * form their own isolated regions, while several adjacent squares all count
   * as a single region.
   *
   * In the example above, the following nine regions are visible, each marked
   * with a distinct digit:
   *
   * 11.2.3..-->
   * .1.2.3.4
   * ....5.6.
   * 7.8.55.9
   * .88.5...
   * 88..5..8
   * .8...8..
   * 88.8.88.-->
   * |      |
   * V      V
   *
   * Of particular interest is the region marked 8; while it does not appear
   * contiguous in this small view, all of the squares marked 8 are connected
   * when considering the whole 128x128 grid. In total, in this example, 1242
   * regions are present.
   *
   * How many regions are present given your key string?
   */

  def regions(used: Set[Pos]): Set[Set[Pos]] =

    val graph: Graph[Pos] = used.map(p => p -> p.adjacent4.intersect(used)).toMap

    @tailrec
    def loop(todo: Set[Pos], regions: Set[Set[Pos]] = Set.empty): Set[Set[Pos]] =
      if todo.isEmpty then
        regions
      else
        val square = todo.head
        val region = Paths.reachable(square, graph)
        loop(todo -- region - square, regions + region)
    loop(used)

  override lazy val answer2: Int = regions(used).size
