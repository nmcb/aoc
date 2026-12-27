package aoc2018

import nmcb.*
import nmcb.predef.*
import nmcb.pos.{*, given}

import scala.annotation.tailrec

object Day13 extends AoC:

  /**
   * Part 1:
   *
   * A crop of this size requires significant logistics to transport produce,
   * soil, fertilizer, and so on. The Elves are very busy pushing things around
   * in carts on some kind of rudimentary system of tracks they've come up with.
   *
   * Seeing as how cart-and-track systems don't appear in recorded history for
   * another 1000 years, the Elves seem to be making this up as they go along.
   * They haven't even figured out how to avoid collisions yet.
   *
   * You map out the tracks (your puzzle input) and see where you can help.
   *
   * Tracks consist of straight paths (| and -), curves (/ and \), and
   * intersections (+). Curves connect exactly two perpendicular pieces of
   * track; for example, this is a closed loop:
   *
   * /----\
   * |    |
   * |    |
   * \----/
   *
   * Intersections occur when two perpendicular paths cross. At an
   * intersection, a cart is capable of turning left, turning right, or
   * continuing straight. Here are two loops connected by two intersections:
   *
   * /-----\
   * |     |
   * |  /--+--\
   * |  |  |  |
   * \--+--/  |
   *    |     |
   *    \-----/
   *
   * Several carts are also on the tracks. Carts always face either up (^),
   * down (v), left (<), or right (>). (On your initial map, the track under
   * each cart is a straight path matching the direction the cart is facing.)
   *
   * Each time a cart has the option to turn (by arriving at any intersection),
   * it turns left the first time, goes straight the second time, turns right
   * the third time, and then repeats those directions starting again with left
   * the fourth time, straight the fifth time, and so on. This process is
   * independent of the particular intersection at which the cart has arrived,
   * that is, the cart has no per-intersection memory.
   *
   * Carts all move at the same speed; they take turns moving a single step at
   * a time. They do this based on their current location: carts on the top
   * row move first (acting from left to right), then carts on the second row
   * move (again from left to right), then carts on the third row, and so on.
   * Once each cart has moved one step, the process repeats; each of these
   * loops is called a tick.
   *
   * For example, suppose there are two carts on a straight track:
   *
   * |  |  |  |  |
   * v  |  |  |  |
   * |  v  v  |  |
   * |  |  |  v  X
   * |  |  ^  ^  |
   * ^  ^  |  |  |
   * |  |  |  |  |
   *
   * First, the top cart moves. It is facing down (v), so it moves down one
   * square. Second, the bottom cart moves. It is facing up (^), so it moves
   * up one square. Because all carts have moved, the first tick ends. Then,
   * the process repeats, starting with the first cart. The first cart moves
   * down, then the second cart moves up - right into the first cart,
   * colliding with it! (The location of the crash is marked with an X.) This
   * ends the second and last tick.
   *
   * Here is a longer example:
   *
   * /->-\
   * |   |  /----\
   * | /-+--+-\  |
   * | | |  | v  |
   * \-+-/  \-+--/
   *   \------/
   *
   * /-->\
   * |   |  /----\
   * | /-+--+-\  |
   * | | |  | |  |
   * \-+-/  \->--/
   *   \------/
   *
   * /---v
   * |   |  /----\
   * | /-+--+-\  |
   * | | |  | |  |
   * \-+-/  \-+>-/
   *   \------/
   *
   * /---\
   * |   v  /----\
   * | /-+--+-\  |
   * | | |  | |  |
   * \-+-/  \-+->/
   *   \------/
   *
   * /---\
   * |   |  /----\
   * | /->--+-\  |
   * | | |  | |  |
   * \-+-/  \-+--^
   *   \------/
   *
   * /---\
   * |   |  /----\
   * | /-+>-+-\  |
   * | | |  | |  ^
   * \-+-/  \-+--/
   *   \------/
   *
   * /---\
   * |   |  /----\
   * | /-+->+-\  ^
   * | | |  | |  |
   * \-+-/  \-+--/
   *   \------/
   *
   * /---\
   * |   |  /----<
   * | /-+-->-\  |
   * | | |  | |  |
   * \-+-/  \-+--/
   *   \------/
   *
   * /---\
   * |   |  /---<\
   * | /-+--+>\  |
   * | | |  | |  |
   * \-+-/  \-+--/
   *   \------/
   *
   * /---\
   * |   |  /--<-\
   * | /-+--+-v  |
   * | | |  | |  |
   * \-+-/  \-+--/
   *   \------/
   *
   * /---\
   * |   |  /-<--\
   * | /-+--+-\  |
   * | | |  | v  |
   * \-+-/  \-+--/
   *   \------/
   *
   * /---\
   * |   |  /<---\
   * | /-+--+-\  |
   * | | |  | |  |
   * \-+-/  \-<--/
   *   \------/
   *
   * /---\
   * |   |  v----\
   * | /-+--+-\  |
   * | | |  | |  |
   * \-+-/  \<+--/
   *   \------/
   *
   * /---\
   * |   |  /----\
   * | /-+--v-\  |
   * | | |  | |  |
   * \-+-/  ^-+--/
   *   \------/
   *
   * /---\
   * |   |  /----\
   * | /-+--+-\  |
   * | | |  X |  |
   * \-+-/  \-+--/
   *   \------/
   *
   * After following their respective paths for a while, the carts eventually
   * crash. To help prevent crashes, you'd like to know the location of the
   * first crash. Locations are given in X,Y coordinates, where the furthest
   * left column is X=0 and the furthest top row is Y=0:
   *
   *            111
   *  0123456789012
   * 0/---\
   * 1|   |  /----\
   * 2| /-+--+-\  |
   * 3| | |  X |  |
   * 4\-+-/  \-+--/
   * 5  \------/
   *
   * In this example, the location of the first crash is 7,3.
   */

  enum Turn derives CanEqual:
    case Left
    case Straight
    case Right

    def next: Turn =
      this match
        case Left     => Straight
        case Straight => Right
        case Right    => Left

  import Turn.*

  extension (d: Dir)

    infix def follow(c: Char): Dir =
      (d, c).runtimeChecked match
        case (_, '|') | (_, '-') => d
        case (N, '/')            => E
        case (E, '/')            => N
        case (S, '/')            => W
        case (W, '/')            => S
        case (N, '\\')           => W
        case (E, '\\')           => S
        case (S, '\\')           => E
        case (W, '\\')           => N

    infix def turn(turn: Turn): Dir =
      (d, turn) match
        case (N, Left)     => W
        case (E, Left)     => N
        case (S, Left)     => E
        case (W, Left)     => S
        case (N, Right)    => E
        case (E, Right)    => S
        case (S, Right)    => W
        case (W, Right)    => N
        case (_, Straight) => d

  case class Cart(pos: Pos, dir: Dir, atIntersection: Turn = Left):

    def move(grid: Grid[Char]): Cart =
      val c = grid.getOption(pos step dir)
      c.runtimeChecked match
        case Some('|') | Some('-')  => copy(pos = pos step dir)
        case Some('/') | Some('\\') => copy(pos = pos step dir, dir = dir follow c.get)
        case Some('+')              => copy(pos = pos step dir, dir = dir turn atIntersection, atIntersection = atIntersection.next)

  val (grid: Grid[Char], carts: Vector[Cart]) =

    val matrix = Grid.fromLines(lines)

    val carts =
      for
        y <- (0 until matrix.sizeY).toVector
        x <- (0 until matrix.sizeX).toVector
      yield
        matrix.getOption((x, y)) match
          case Some('^') => Some(Cart((x, y), N))
          case Some('>') => Some(Cart((x, y), E))
          case Some('v') => Some(Cart((x, y), S))
          case Some('<') => Some(Cart((x, y), W))
          case _         => None

    val grid =
      matrix.map:
        case '^' | 'v' => '|'
        case '<' | '>' => '-'
        case c         => c


    (grid, carts.flatten)

  /**
   * Don't move all carts per iteration, or we'll miss collisions that pass each other, e.g.:
   *
   * # step 1
   * --><--
   *
   * # step 2
   * --<>--
   *
   */
  def solve1(value: Grid[Char], carts: Vector[Cart]): Pos =
    @tailrec
    def loop(todo: Vector[Cart], done: Vector[Cart] = Vector.empty): Pos =
      val counts = (todo ++ done).map(_.pos).countElements[Int]
      if counts.exists(_.count > 1) then
        counts.maxBy(_.count).pos
      else if todo.isEmpty then
        loop(todo = done.sortBy(_.pos))
      else
        loop(todo = todo.tail, done = todo.head.move(grid) +: done)
    loop(carts.sortBy(_.pos))

  extension (pos: Pos)

    def asString: String =
      s"${pos.x},${pos.y}"

  override lazy val answer1: String = solve1(grid, carts).asString

  /**
   * Part 2:
   *
   * There isn't much you can do to prevent crashes in this ridiculous system.
   * However, by predicting the crashes, the Elves know where to be in advance
   * and instantly remove the two crashing carts the moment any crash occurs.
   *
   * They can proceed like this for a while, but eventually, they're going to
   * run out of carts. It could be useful to figure out where the last cart
   * that hasn't crashed will end up.
   *
   * For example:
   *
   * />-<\
   * |   |
   * | /<+-\
   * | | | v
   * \>+</ |
   *   |   ^
   *   \<->/
   *
   * /---\
   * |   |
   * | v-+-\
   * | | | |
   * \-+-/ |
   *   |   |
   *   ^---^
   *
   * /---\
   * |   |
   * | /-+-\
   * | v | |
   * \-+-/ |
   *   ^   ^
   *   \---/
   *
   * /---\
   * |   |
   * | /-+-\
   * | | | |
   * \-+-/ ^
   *   |   |
   *   \---/
   *
   * After four very expensive crashes, a tick ends with only one cart
   * remaining; its final location is 6,4.
   *
   * What is the location of the last cart at the end of the first tick where
   * it is the only cart left?
   */

  def solve2(value: Grid[Char], carts: Vector[Cart]): Pos =
    @tailrec
    def loop(todo: Vector[Cart], done: Vector[Cart] = Vector.empty): Pos =
      if (todo ++ done).size == 1 then
        /** don't forget to move the last cart one tick */
        (todo ++ done).head.move(grid).pos
      else if todo.isEmpty then
        loop(todo = done.sortBy(_.pos))
      else
        val moved  = todo.head.move(grid)
        val counts = (moved +: (todo.tail ++ done)).map(_.pos).countElements[Int]
        counts.find(_.count > 1) match
          case Some(pos, _) => loop(todo = todo.tail.filterNot(_.pos == pos), done = done.filterNot(_.pos == pos))
          case None         => loop(todo = todo.tail, done = moved +: done)
    loop(carts.sortBy(_.pos))

  override lazy val answer2: String = solve2(grid, carts).asString
