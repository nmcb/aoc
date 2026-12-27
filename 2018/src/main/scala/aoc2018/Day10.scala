package aoc2018

import aoc2018.Day10.Box.bounding
import nmcb.*
import nmcb.pos.*

import scala.annotation.*
import scala.math.Integral.Implicits.*
import scala.math.Ordering.Implicits.*

object Day10 extends AoC:

  /**
   * Part 1:
   *
   * It's no use; your navigation system simply isn't capable of providing
   * walking directions in the arctic circle, and certainly not in 1018.
   *
   * The Elves suggest an alternative. In times like these, North Pole rescue
   * operations will arrange points of light in the sky to guide missing Elves
   * back to base. Unfortunately, the message is easy to miss: the points move
   * slowly enough that it takes hours to align them, but have so much
   * momentum that they only stay aligned for a second. If you blink at the
   * wrong time, it might be hours before another message appears.
   *
   * You can see these points of light floating in the distance, and record
   * their position in the sky and their velocity, the relative change in
   * position per second (your puzzle input). The coordinates are all given
   * from your perspective; given enough time, those positions and velocities
   * will move the points into a cohesive message!
   *
   * Rather than wait, you decide to fast-forward the process and calculate
   * what the points will eventually spell.
   *
   * For example, suppose you note the following points:
   *
   * position=< 9,  1> velocity=< 0,  2>
   * position=< 7,  0> velocity=<-1,  0>
   * position=< 3, -2> velocity=<-1,  1>
   * position=< 6, 10> velocity=<-2, -1>
   * position=< 2, -4> velocity=< 2,  2>
   * position=<-6, 10> velocity=< 2, -2>
   * position=< 1,  8> velocity=< 1, -1>
   * position=< 1,  7> velocity=< 1,  0>
   * position=<-3, 11> velocity=< 1, -2>
   * position=< 7,  6> velocity=<-1, -1>
   * position=<-2,  3> velocity=< 1,  0>
   * position=<-4,  3> velocity=< 2,  0>
   * position=<10, -3> velocity=<-1,  1>
   * position=< 5, 11> velocity=< 1, -2>
   * position=< 4,  7> velocity=< 0, -1>
   * position=< 8, -2> velocity=< 0,  1>
   * position=<15,  0> velocity=<-2,  0>
   * position=< 1,  6> velocity=< 1,  0>
   * position=< 8,  9> velocity=< 0, -1>
   * position=< 3,  3> velocity=<-1,  1>
   * position=< 0,  5> velocity=< 0, -1>
   * position=<-2,  2> velocity=< 2,  0>
   * position=< 5, -2> velocity=< 1,  2>
   * position=< 1,  4> velocity=< 2,  1>
   * position=<-2,  7> velocity=< 2, -2>
   * position=< 3,  6> velocity=<-1, -1>
   * position=< 5,  0> velocity=< 1,  0>
   * position=<-6,  0> velocity=< 2,  0>
   * position=< 5,  9> velocity=< 1, -2>
   * position=<14,  7> velocity=<-2,  0>
   * position=<-3,  6> velocity=< 2, -1>
   *
   * Each line represents one point. Positions are given as <X, Y> pairs: X
   * represents how far left (negative) or right (positive) the point appears,
   * while Y represents how far up (negative) or down (positive) the point
   * appears.
   *
   * At 0 seconds, each point has the position given. Each second, each
   * point's velocity is added to its position. So, a point with velocity
   * <1, -2> is moving to the right, but is moving upward twice as quickly.
   * If this point's initial position were <3, 9>, after 3 seconds, its
   * position would become <6, 3>.
   *
   * Over time, the points listed above would move like this:
   *
   * Initially:
   *
   * ........#.............
   * ................#.....
   * .........#.#..#.......
   * ......................
   * #..........#.#.......#
   * ...............#......
   * ....#.................
   * ..#.#....#............
   * .......#..............
   * ......#...............
   * ...#...#.#...#........
   * ....#..#..#.........#.
   * .......#..............
   * ...........#..#.......
   * #...........#.........
   * ...#.......#..........
   *
   * After 1 second:
   *
   * ......................
   * ......................
   * ..........#....#......
   * ........#.....#.......
   * ..#.........#......#..
   * ......................
   * ......#...............
   * ....##.........#......
   * ......#.#.............
   * .....##.##..#.........
   * ........#.#...........
   * ........#...#.....#...
   * ..#...........#.......
   * ....#.....#.#.........
   * ......................
   * ......................
   *
   * After 2 seconds:
   *
   * ......................
   * ......................
   * ......................
   * ..............#.......
   * ....#..#...####..#....
   * ......................
   * ........#....#........
   * ......#.#.............
   * .......#...#..........
   * .......#..#..#.#......
   * ....#....#.#..........
   * .....#...#...##.#.....
   * ........#.............
   * ......................
   * ......................
   * ......................
   *
   * After 3 seconds:
   *
   * ......................
   * ......................
   * ......................
   * ......................
   * ......#...#..###......
   * ......#...#...#.......
   * ......#...#...#.......
   * ......#####...#.......
   * ......#...#...#.......
   * ......#...#...#.......
   * ......#...#...#.......
   * ......#...#..###......
   * ......................
   * ......................
   * ......................
   * ......................
   *
   * After 4 seconds:
   *
   * ......................
   * ......................
   * ......................
   * ............#.........
   * ........##...#.#......
   * ......#.....#..#......
   * .....#..##.##.#.......
   * .......##.#....#......
   * ...........#....#.....
   * ..............#.......
   * ....#......#...#......
   * .....#.....##.........
   * ...............#......
   * ...............#......
   * ......................
   * ......................
   *
   * After 3 seconds, the message appeared briefly: HI. Of course, your message
   * will be much longer and will take many more seconds to appear.
   *
   * What message will eventually appear in the sky?
   */

  case class Box(min: Pos, max: Pos):
    
    infix def union(that: Box): Box =
      Box(min minimize that.min, max maximize that.max)

    def area: Long =
      val delta = max - min
      delta.x.toLong * delta.y.toLong

  object Box:

    def apply(p: Pos): Box = Box(p, p)

    def bounding(ps: IterableOnce[Pos]): Box =
      ps.iterator.map(apply).reduce(_ union _)


  case class Point(position: Pos, velocity: Pos):

    def step(t: Int): Point = Point(position + velocity * t, velocity)

  object Point:

    def fromString(s: String): Point =
      s.trim match
        case s"position=<$x, $y> velocity=<$vx, $vy>" =>
          Point((x.trim.toInt, y.trim.toInt), (vx.trim.toInt, vy.trim.toInt))


  // returns the range containing the first domain which yields at least `x` as its codomain, starting from `min`.
  def exponentialLower[A, B](f: A => B, min: A)(x: B)(using int: Integral[A], ord: Ordering[B]): (A, A) =
    val a0 = int.zero
    val a1 = int.one
    val a2 = int.fromInt(2)

    @tailrec
    def loop(lo: A, hi: A): (A, A) =
      if f(min + hi) >= x then (min + lo + a1, min + hi + a1) else loop(hi, a2 * hi)
    if f(min) < x then loop(a0, a1) else  (min, min + a1)

  // returns the first domain, which yields at least `x` as its codomain.
  def binaryLower[A, B](f: A => B, min: A, max: A)(x: B)(using int: Integral[A], ord: Ordering[B]): A =
    val a1 = int.one
    val a2 = int.fromInt(2)

    @tailrec
    def loop(lo: A, hi: A): A =
      if lo >= hi then
        lo
      else
        val mid = (hi - lo) / a2 + lo
        if f(mid) >= x then loop(lo, mid) else loop(mid + a1, hi)

    loop(min, max)

  def exponentialBinaryLower[A, B](f: A => B, min: A)(x: B)(using Integral[A], Ordering[B]): A =
    val (min2, max) = exponentialLower(f, min)(x)
    binaryLower(f, min2, max)(x)

  def boundingArea(points: Vector[Point]): Int => Long =
    t => bounding(points.map(_.step(t).position)).area

  val points: Vector[Point] = lines.map(Point.fromString)

  extension (points: Vector[Point]) def asString: String =
    val positions     = points.map(_.position)
    val Box(min, max) = Box.bounding(points.map(_.position))
    val positionsSet  = positions.toSet

    (min.y to max.y).foldLeft(StringBuffer())((sb,y) => (min.x to max.x).foldLeft(sb)((sb,x) =>
      if positionsSet.contains((x, y)) then sb.append('#') else sb.append('.')
    ).append('\n')).toString

  val (sky: Vector[Point], fastest: Int) =
    def slope(t: Int): Long = boundingArea(points)(t + 1) - boundingArea(points)(t)
    val fastest: Int        = exponentialBinaryLower(slope, 0)(0L)
    val sky: Vector[Point]  = points.map(_.step(fastest))
    (sky, fastest)

  override lazy val answer1: String = "\n" + sky.asString

  /**
   * Part 2:
   *
   * Good thing you didn't have to wait, because that would have taken a long
   * time - much longer than the 3 seconds in the example above.
   *
   * Impressed by your sub-hour communication capabilities, the Elves are
   * curious: exactly how many seconds would they have needed to wait for that
   * message to appear?
   */

  override lazy val answer2: Int = fastest
