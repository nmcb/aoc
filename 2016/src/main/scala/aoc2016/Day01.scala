package aoc2016

import nmcb.*
import nmcb.pos.{*, given}

import scala.annotation.tailrec
import scala.util.Try

object Day01 extends AoC:

  /**
   * Part 1:
   *
   * Santa's sleigh uses a very high-precision clock to guide its movements,
   * and the clock's oscillator is regulated by stars. Unfortunately, the
   * stars have been stolen... by the Easter Bunny. To save Christmas, Santa
   * needs you to retrieve all fifty stars by December 25th.
   *
   * Collect stars by solving puzzles. Two puzzles will be made available on
   * each day in the Advent calendar; the second puzzle is unlocked when you
   * complete the first. Each puzzle grants one star. Good luck!
   *
   * You're airdropped near Easter Bunny Headquarters in a city somewhere.
   * "Near", unfortunately, is as close as you can get - the instructions on
   * the Easter Bunny Recruiting Document the Elves intercepted start here,
   * and nobody had time to work them out further.
   *
   * The Document indicates that you should start at the given coordinates
   * (where you just landed) and face North. Then, follow the provided
   * sequence: either turn left (L) or right (R) 90 degrees, then walk
   * forward the given number of blocks, ending at a new intersection.
   *
   * There's no time to follow such ridiculous instructions on foot, though,
   * so you take a moment and work out the destination. Given that you can
   * only walk on the street grid of the city, how far is the shortest path
   * to the destination?
   *
   * For example:
   *
   * - Following R2, L3 leaves you 2 blocks East and 3 blocks North, or 5
   *   blocks away.
   * - R2, R2, R2 leaves you 2 blocks due South of your starting position,
   *   which is 2 blocks away.
   * - R5, L5, R5, R3 leaves you 12 blocks away.
   * -
   * How many blocks away is Easter Bunny HQ?
   */

  case class Command(turn: Char, dist: Int)

  object Command:
    def fromString(s: String): Command =
      Try(Command(s.trim.head, s.trim.tail.toInt))
        .getOrElse(sys.error(s"unable to parse: $s"))

  case class Me(pos: Pos, dir: Dir):

    infix def process(cmd: Command): Vector[Me] =
      (dir, cmd.turn).runtimeChecked match
        case (N, 'L') | (S, 'R') => (1 to cmd.dist).map(dist => copy(pos.translate(dx = -dist), W)).toVector
        case (E, 'L') | (W, 'R') => (1 to cmd.dist).map(dist => copy(pos.translate(dy = +dist), N)).toVector
        case (S, 'L') | (N, 'R') => (1 to cmd.dist).map(dist => copy(pos.translate(dx = +dist), E)).toVector
        case (W, 'L') | (E, 'R') => (1 to cmd.dist).map(dist => copy(pos.translate(dy = -dist), S)).toVector

  object Me:
    val airDrop: Me = Me(pos = Pos.origin, dir = N)

  def solve1(commands: Vector[Command], start: Me): Long =
    commands.foldLeft(Vector(start))(_.last process _).last.pos.manhattanDistance(Pos.origin)

  val commands: Vector[Command] = input.mkString.split(',').map(Command.fromString).toVector

  override lazy val answer1: Long = solve1(commands, Me.airDrop)

  /**
   * Part 2:
   *
   * Then, you notice the instructions continue on the back of the Recruiting
   * Document. Easter Bunny HQ is actually at the first location you visit
   * twice.
   *
   * For example, if your instructions are R8, R4, R4, R8, the first location
   * you visit twice is 4 blocks away, due East.
   *
   * How many blocks away is the first location you visit twice?
   */

  def solve2(commands: Vector[Command], start: Me): Long =
    @tailrec
    def solve(commands: Vector[Command], path: Vector[Me]): Me =
      @tailrec
      def twice(test: Vector[Me], visited: Vector[Me]): Option[Me] =
        test.runtimeChecked match
          case Vector() => None
          case h +: t if visited.exists(me => me.pos == h.pos) => Some(h)
          case _ +: t => twice(t, visited)

      val h +: t = commands: @unchecked
      val next = path.last.process(h)
      if twice(next, path).nonEmpty then twice(next, path).get else solve(t :+ h, path :++ next)

    solve(commands, Vector(start)).pos.manhattanDistance(Pos.origin)

  override lazy val answer2: Long = solve2(commands, Me.airDrop)
