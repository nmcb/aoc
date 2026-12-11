package aoc2021

import nmcb.*

import scala.util.matching.Regex

object Day22 extends AoC:

  val StepLit: Regex =
    """(on|off) x=([-+]?\d+)..([-+]?\d+),y=([-+]?\d+)..([-+]?\d+),z=([-+]?\d+)..([-+]?\d+)""".r


  case class Box(x: Int, y: Int, z: Int) derives CanEqual:

    def +(that: Box): Box =
      Box(x + that.x, y + that.y, z + that.z)

    def <=(that: Box): Boolean =
      x <= that.x && y <= that.y && z <= that.z

    def min(that: Box): Box =
      Box(x.min(that.x), y.min(that.y), z.min(that.z))

    def max(that: Box): Box =
      Box(x.max(that.x), y.max(that.y), z.max(that.z))

  case class Cube(min: Box, max: Box):

    def size: Long =
      val xs = max.x - min.x + 1L
      val ys = max.y - min.y + 1L
      val zs = max.z - min.z + 1L
      xs * ys * zs

    infix def union(that: Cube): Cube =
      val minMin = min.min(that.min)
      val maxMax = max.max(that.max)
      Cube(minMin, maxMax)

    infix def intersect(that: Cube): Option[Cube] =
      val maxMin = min.max(that.min)
      val minMax = max.min(that.max)
      Option.when(maxMin <= minMax)(Cube(maxMin, minMax))

  case class CubeStep(on: Boolean, cube: Cube)
  
  object Cube:

    def within(cube: Cube): Boolean =
      Box(-50, -50, -50) <= cube.min && cube.max <= Box(50, 50, 50)

    extension (count: (Cube, Int))
      def cube: Cube = count._1
      def count: Int = count._2

    def reboot(steps: Vector[CubeStep]): Long =
      val counts = steps.foldLeft(Map.empty[Cube, Int]): (result, step) =>
        val removals  = result.toVector.flatMap((cube, count) => (step.cube intersect cube).map(_ -> -count))
        val additions = if step.on then Vector(step.cube -> 1) else Vector.empty
        (removals ++ additions)
          .foldLeft(result): (result, change) =>
            result.updated(change.cube, result.getOrElse(change.cube, 0) + change.count)
          .filterNot(_.count == 0)
      counts.map((cube, n) => cube.size * n).sum

  lazy val steps: Vector[CubeStep] =
    lines.collect:
      case StepLit(on, x0, x1, y0, y1, z0, z1) =>
        val min = Box(x0.toInt, y0.toInt, z0.toInt)
        val max = Box(x1.toInt, y1.toInt, z1.toInt)
        val set = on == "on"
        CubeStep(set, Cube(min, max))

  override lazy val answer1: Int  = Cube.reboot(steps.filter(step => Cube.within(step.cube))).toInt
  override lazy val answer2: Long = Cube.reboot(steps)
