package aoc2016

import nmcb.*

import scala.annotation.tailrec

object Day03 extends AoC:

  /**
   * Part 1:
   *
   * Now that you can think clearly, you move deeper into the labyrinth of
   * hallways and office furniture that makes up this part of Easter Bunny HQ.
   * This must be a graphic design department; the walls are covered in
   * specifications for triangles.
   *
   * Or are they?
   *
   * The design document gives the side lengths of each triangle it describes,
   * but... 5 10 25? Some of these aren't triangles. You can't help but mark
   * the impossible ones.
   *
   * In a valid triangle, the sum of any two sides must be larger than the
   * remaining side. For example, the "triangle" given above is impossible,
   * because 5 + 10 is not larger than 25.
   *
   * In your puzzle input, how many of the listed triangles are possible?
   */

  type Triangle = Vector[Int]

  extension (triangle: Triangle)
    def a: Int = triangle(0)
    def b: Int = triangle(1)
    def c: Int = triangle(2)

    def isValid: Boolean = triangle.permutations.forall(t => t.a + t.b > t.c)

  object Triangle:

    def fromLine(s: String): Vector[Int] =
      val sides = s.trim.split("\\s+")
      Vector(sides(0).toInt, sides(1).toInt, sides(2).toInt)

  val triangles: Vector[Triangle] = lines.map(Triangle.fromLine)

  override lazy val answer1: Int = triangles.count(_.isValid)

  /**
   * Part 2:
   *
   * Now that you've helpfully marked up their design documents, it occurs to
   * you that triangles are specified in groups of three vertically. Each set
   * of three numbers in a column specifies a triangle. Rows are unrelated.
   *
   * For example, given the following specification, numbers with the same
   * hundreds digit would be part of the same triangle:
   *
   * 101 301 501
   * 102 302 502
   * 103 303 503
   * 201 401 601
   * 202 402 602
   * 203 403 603
   *
   * In your puzzle input, and instead reading by columns, how many of the
   * listed triangles are possible?
   */

  @tailrec
  def triangulate(todo: Vector[Int], result: Vector[Triangle] = Vector.empty): Vector[Triangle] =
    todo match
      case a +: b +: c +: rest => triangulate(rest, result :+ Vector(a, b, c))
      case _                   => result


  override lazy val answer2: Int = triangulate(triangles.transpose.flatten).count(_.isValid)
