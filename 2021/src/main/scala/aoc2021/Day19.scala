package aoc2021

import nmcb.*
import predef.*

import scala.annotation.tailrec

object Day19 extends AoC:

  case class Scanner(idx: Int, report: Set[Vec3])

  val scanners: Vector[Scanner] =
    lines
      .foldLeft(Vector.empty[Vector[Vec3]]): (a, l) =>
        if l.startsWith("--- scanner") then
          Vector.empty[Vec3] +: a
        else if l.isEmpty then
          a
        else
          (Vec3.parse(l) +: a.head) +: a.tail
      .reverse
      .zipWithIndex
      .map((report,index) => Scanner(index, report.toSet))

  def orientations(pos: Vec3): Vector[Vec3] =
    val Vec3(x, y, z) = pos
    Vector(
       Vec3(+x , +y, +z), Vec3(-y, +x, +z), Vec3(-x, -y, +z), Vec3(+y, -x, +z),
       Vec3(-x , +y, -z), Vec3(+y, +x, -z), Vec3(+x, -y, -z), Vec3(-y, -x, -z),
       Vec3(-z , +y, +x), Vec3(-z, +x, -y), Vec3(-z, -y, -x), Vec3(-z, -x, +y),
       Vec3(+z , +y, -x), Vec3(+z, +x, +y), Vec3(+z, -y, +x), Vec3(+z, -x, -y),
       Vec3(+x , -z, +y), Vec3(-y, -z, +x), Vec3(-x, -z, -y), Vec3(+y, -z, -x),
       Vec3(+x , +z, -y), Vec3(-y, +z, -x), Vec3(-x, +z, +y), Vec3(+y, +z, +x),
     )

  /**
   * For each orientation we count how often each offset between a known beacon and a reported
   * beacon occurs.  As both are sets, that count equals the number of beacons that overlap when
   * the report is translated by that offset, so we don't need to translate and count the whole
   * report for every pair of beacons.
   */
  def find(beacons: Set[Vec3], scanner: Scanner): Option[(transposed: Set[Vec3], position: Vec3)] =
    import collection.mutable

    def position(transposed: Set[Vec3]): Option[Vec3] =
      val counts = mutable.HashMap.empty[Vec3, Int]
      val result =
        for
          local    <- beacons.iterator
          remote   <- transposed.iterator
          position  = remote - local
          count     = counts.getOrElse(position, 0) + 1
          _         = counts.update(position, count)
          if count >= 10
        yield
          position
      result.nextOption()

    val result =
      for
        transposed <- scanner.report.map(orientations).transpose.map(_.toSet).iterator
        position   <- position(transposed)
      yield
        (transposed = transposed.map(_ + position), position = position)

    result.nextOption()

  def solve(scanners: Vector[Scanner]): (beacons: Set[Vec3], positions: Set[Vec3]) =

    @tailrec
    def go(todo: Vector[Scanner], known: Set[Vec3], found: Set[Vec3], scanners: Set[Vec3]): (beacons: Set[Vec3], positions: Set[Vec3]) =
      val beacons = known ++ found
      if todo.isEmpty then
        (beacons, scanners)
      else
        val result =
          for
            scanner                 <- todo
            (transposed, positions) <- find(found, scanner)
          yield
            (matched = scanner, oriented = transposed, positions = positions)
        val matched   = result.map(_.matched)
        val oriented  = result.map(_.oriented)
        val positions = result.map(_.positions)
          
        val next = todo.filterNot(matched.contains)
        val pack = oriented.reduce(_ ++ _)
        go(next, beacons, pack, scanners ++ positions)

    go(scanners.tail, Set.empty, scanners.head.report, Set(Vec3.origin))

  import Vec3.manhattanDistance

  lazy val (beacons: Set[Vec3], positions: Set[Vec3]) = solve(scanners)
  override lazy val answer1: Int = beacons.size
  override lazy val answer2: Int = positions.allPairs.map(manhattanDistance).max
