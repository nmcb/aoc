package aoc2026

import nmcb.*
import nmcb.predef.*
import nmcb.pos.*

import scala.annotation.tailrec

object Day09 extends AoC:

  /**
   * Part 1:
   *
   * Day 9: Peaceful Parlour
   *
   * The Elves don't actually need a shipment of anything from this ice cream parlor.
   * They just wanted to stop for ice cream.
   *
   * You all head inside and start to order when the staff there politely inform you
   * that their soft serve machine is currently broken. Seeing the look of dismay on
   * the Elves' faces, you sigh and ask for a screwdriver.
   *
   * The inside of the machine is a tangled mess of wires. You locate the mainboard
   * and discover that something has damaged most of the traces! The side with all
   * the components seems fine, so you make a quick sketch of the damaged side
   * (your puzzle input).
   *
   * The mainboard uses an unusual design; everything is aligned to a grid. Each
   * position on the grid contains one of the following tiles:
   *
   *   - # is an obstruction; no traces can pass through this tile.
   *   - . is a damaged trace. A trace clearly was supposed to be here, but you can't
   *     tell what shape it needs to be.
   *   - | is a vertical trace. It connects to the tiles above and below it.
   *   - is a horizontal trace. It connects to its left and right.
   *   - The last four types of tiles are all corner-shaped traces:
   *     - F connects to the tile below it and the tile to the right.
   *     - 7 connects to the tile below it and the tile to the left.
   *     - L connects to the tile above it and the tile to the right.
   *     - J connects to the tile above it and the tile to the left.
   *   
   * Every tile on this side of the mainboard is supposed to be either an obstruction
   * or a trace; you just need to figure out what the damaged traces are supposed to be.
   * Fortunately, if you can figure out the traces, the ice cream parlor has a PCB
   * printer you can use to make a replacement mainboard.
   *
   * You aren't sure why, but on this side of the mainboard, traces always seem to connect
   * in exactly two directions. (There are no T-shaped junctions, for example.) With that
   * knowledge, you should be able to work out what some of the damaged traces must be!
   *
   * For example:
   *
   * ...#..
   * ......
   * F...F.
   * L..7..
   * ......
   * ...#..
   * 
   * This mainboard has many damaged traces, but there are a few damaged traces that could
   * only possibly be a single shape. For instance, the top left corner must be an F shape,
   * since there is no trace above it or to its left:
   *
   * F..#..
   * ......
   * F...F.
   * L..7..
   * ......
   * ...#..
   * 
   * Similarly, the damaged trace just left of the topmost obstruction must be a 7 shape,
   * since it can't connect to anything above it, nor can it connect to an obstruction:
   *
   * F.7#..
   * ......
   * F...F.
   * L..7..
   * ......
   * ...#..
   * 
   * Now, there is enough information to deduce the shape of the trace between those two:
   * it must be a - shape, since there are already two adjacent traces connecting to it:
   *
   * F-7#..
   * ......
   * F...F.
   * L..7..
   * ......
   * ...#..
   * 
   * Continuing in this way, deduce the shape of as many of the damaged traces as you can.
   * In this example, you would end up with this:
   *
   * F-7#F7
   * L.....
   * F..JF.
   * L..7..
   * F.....
   * L-J#LJ
   * 
   * The Elves are worried about how long the new mainboard will take to print. Each trace
   * requires a different number of microseconds to print:
   *
   * - | takes 2 microseconds to print.
   * - - takes 3 microseconds to print.
   * - F takes 5 microseconds to print.
   * - 7 takes 7 microseconds to print.
   * - L takes 11 microseconds to print.
   * - J takes 13 microseconds to print.
   * 
   * However, these are only the base print times; to find the actual print time of a tile,
   * you need to multiply the base print time by the tile's position factor. The position
   * factor starts at 1; it goes up by 1 for each tile between this tile and the top edge
   * of the board, and it goes up by 1000 for each tile between this tile and the left
   * edge of the board.
   *
   * So, the print time of a tile in the top-left corner would be multiplied by a position
   * factor of 1 (1 + 0 + 0), whereas the print time of a tile in the bottom-right corner
   * of a board which is 26 tiles tall and 3 tiles wide would be multiplied by a position
   * factor of 2026 (1 + 25 + 2000). (If that bottom-right tile were a J shape, it would
   * take a total of 26338 microseconds (13 * 2026) to print that one trace.)
   *
   * You can estimate how long the new mainboard will take to print by adding up the print
   * time of all of the traces you know about so far. (Don't add any time for obstructions
   * or for damaged traces that you can't deduce the shape of.) In the above example,
   * counting the undamaged traces and the traces that you can deduce must be a specific
   * shape, the total print time would be 290521 microseconds.
   *
   * This tiny mainboard would take 50104 microseconds to print:
   *
   * F-7
   * |#|
   * L-J
   * 
   * This larger mainboard has a lot of damaged traces:
   *
   * ..........
   * .|.F..|...
   * ..|....-..
   * ...L.F-..J
   * L...#...-.
   * .....-...|
   * ..7#L..|..
   * |.........
   * ..||..-.-.
   * ..........
   * 
   * After deducing the shapes of as many traces as possible, this resulting mainboard
   * would take 1853455 microseconds to print:
   *
   * F7F-.....7
   * |||F..|L..
   * ..||FJL-..
   * ...LJF-..J
   * L..7#L..-7
   * F..JF-.F7|
   * |F7#L..|||
   * |||F...JLJ
   * ||||..---7
   * LJLJL----J
   * 
   * Deduce the shapes of as many damaged traces as you can on the soft serve machine's
   * mainboard. How many microseconds would it take to print a partially-repaired mainboard
   * with as many traces as you can deduce?
   */

  type Tile       = Char
  type Tiles      = Set[Tile]
  type Board      = Grid[Tile]
  type Candidates = Grid[Tiles]
  type Link       = (pos: Pos, dir: Dir)

  val obstruction: Tile = '#'
  val damaged: Tile     = '.'

  val connections: Map[Tile, Set[Dir]] =
    Map(
      '#' -> Set.empty,
      '|' -> Set(N, S),
      '-' -> Set(W, E),
      'F' -> Set(S, E),
      '7' -> Set(S, W),
      'L' -> Set(N, E),
      'J' -> Set(N, W)
    )

  val printTimes: Map[Tile, Long] =
    Map(
      '|' -> 2,
      '-' -> 3,
      'F' -> 5,
      '7' -> 7,
      'L' -> 11,
      'J' -> 13
    )

  val traces: Tiles =
    printTimes.keySet

  extension (tile: Tile)

    def connects(d: Dir): Boolean =
      connections(tile).contains(d)

  extension [A](grid: Grid[A])

    def cells: Vector[(Pos, A)] =
      grid.elements.toVector

  extension (candidates: Candidates)

    def tilesAt(p: Pos): Tiles =
      candidates.peekOrElse(p, Set(obstruction))

    def possible(p: Pos, tile: Tile): Boolean =
      Dir.values.forall: d =>
        val linked = tile.connects(d)
        candidates.tilesAt(p step d).exists(n => n.connects(d.opposite) == linked)

    def deduce: Candidates =
      candidates.mapElement: (p, tiles) =>
        if tiles.size > 1 then tiles.filter(tile => candidates.possible(p, tile)) else tiles

    def toBoard: Board =
      candidates.map(_.head)

  extension (grid: Board)

    def toCandidates: Candidates =
      grid.map(tile => if tile == damaged then traces else Set(tile))

    def printTime: Long =
      grid.cells
        .collect:
          case (p, tile) if traces.contains(tile) => printTimes(tile) * (1 + p.y + 1000L * p.x)
        .sum

    def repair: Board =
      @tailrec
      def loop(candidates: Candidates): Candidates =
        val next = candidates.deduce
        if next.matrix == candidates.matrix then candidates else loop(next)
      loop(grid.toCandidates).map(tiles => if tiles.size == 1 then tiles.head else damaged)

  val board: Grid[Tile] = Grid.fromLines(lines)

  override lazy val answer1: Long = board.repair.printTime

  /**
   * Part 2:
   *
   * It still isn't clear where the remaining damaged traces need to go, so you analyze
   * the components on the other side of the mainboard. After some careful scrutiny (and
   * accidentally poking yourself at least once with a particularly sharp bit of wire),
   * you determine that the machine will only function if every trace on the board forms
   * a single connected circuit.
   *
   * You'll need to deduce the shape of every damaged trace on the board so that all of
   * the traces form a single giant closed loop. Consider again where the first example
   * from above left off:
   *
   * F-7#F7
   * L.....
   * F..JF.
   * L..7..
   * F.....
   * L-J#LJ
   *
   * You can repair the rest of the damaged traces to make a single closed loop like this:
   *
   * F-7#F7
   * L7|FJ|
   * FJLJFJ
   * L7F7L7
   * FJ|L7|
   * L-J#LJ
   *
   * Printing the above mainboard would take 662985 microseconds.
   *
   * The larger example mainboard from above can be repaired like this:
   *
   * F7F-7F7F-7
   * |||FJ||L7|
   * ||||FJL-J|
   * |LJLJF---J
   * L--7#L---7
   * F--JF-7F7|
   * |F7#L7||||
   * |||F7|LJLJ
   * |||||L---7
   * LJLJL----J
   *
   * This larger mainboard would take 2663193 microseconds to print.
   *
   * Figure out how to fully repair every damaged trace in the soft serve
   * machine's mainboard. How many microseconds would it take to print?
   */

  /**
   * Credits: Claude Fable 5.2
   */

  enum Circuit:
    case Broken
    case Closed
    case Open(blocked: Vector[Link])

  import Circuit.*

  def around(p: Pos): List[Pos] =
    p :: Dir.values.map(p.step).toList

  extension (candidates: Candidates)

    // narrows the candidates of given positions, and of their neighbours
    // when changed, none if a tile has no candidates left.
    def narrow(todo: List[Pos]): Option[Candidates] =
      @tailrec
      def loop(grid: Candidates, todo: List[Pos]): Option[Candidates] =
        todo match
          case p :: rest if grid.within(p) =>
            val current = grid.peek(p)
            val next    = current.filter(tile => grid.possible(p, tile))
            if next.isEmpty then
              None
            else if next.size == current.size then
              loop(grid, rest)
            else
              loop(grid.updated(p, next), around(p) ++ rest)
          case _ :: rest =>
            loop(grid, rest)
          case _ =>
            Some(grid)
      loop(candidates, todo)

    // follows the connections that are certain, assumes narrowed candidates
    def circuit(total: Int): Circuit =
      val links = candidates.map(_.map(connections).reduce(_ intersect _))
      val cells = links.cells
      val seen  = collection.mutable.Set.empty[Pos]

      def walk(from: Pos, dir: Dir): (Pos, Int) =
        @tailrec
        def loop(current: Pos, dir: Dir, steps: Int): (Pos, Int) =
          val next = current step dir
          seen += next
          val out = links.peek(next) - dir.opposite
          if next == from || out.isEmpty then
            (next, steps + 1)
          else
            loop(next, out.head, steps + 1)
        loop(from, dir, 0)

      // connecting both ends of a path that doesn't cover the whole board would close a loop too early
      val blocked: Vector[Link] =
        cells
          .filter(_.element.size == 1)
          .flatMap: (from, directions) =>
            seen += from
            val (end, steps) = walk(from, directions.head)
            if steps >= 2 && steps + 1 < total then
              Dir.values.find(d => (from step d) == end).map(d => (pos = from, dir = d))
            else
              None

      cells.find((p, directions) => directions.size == 2 && !seen.contains(p)) match
        case Some((p, l)) => if walk(p, l.head).count == total then Closed else Broken
        case None         => Open(blocked)

    def complete(todo: List[Pos], total: Int): Option[Candidates] =
      candidates.narrow(todo).flatMap: narrowed =>
        narrowed.circuit(total) match
          case Broken =>
            None
          case Closed =>
            Some(narrowed)
          case Open(blocked) if blocked.nonEmpty =>
            blocked
              .foldLeft(narrowed)((g, b) => g.updated(b.pos, g.peek(b.pos).filterNot(_.connects(b.dir))))
              .complete(blocked.toList.flatMap((p, _) => around(p)), total)
          case Open(_) =>
            val (p, tiles) = narrowed.cells.filter(_.element.size > 1).minBy(_.element.size)
            tiles
              .iterator
              .flatMap(tile => narrowed.updated(p, Set(tile)).complete(around(p), total))
              .nextOption()

  def solve2(grid: Board): Long =
    val candidates = grid.toCandidates
    val todo       = candidates.cells.map((p, _) => p).toList
    val total      = grid.count(_ != obstruction)
    candidates
      .complete(todo, total)
      .map(_.toBoard.printTime)
      .getOrElse(sys.error("no single closed circuit possible"))

  /**
   * **How part 2 of Day 09 works**
   *
   * Part 2 is a constraint search: every tile keeps a set of shapes it
   * could still be, those sets are shrunk by logic until nothing more
   * follows, and only then does the solver guess and backtrack.
   *
   * **1. The state: `Candidates`**
   *
   * `solve2` turns the board into a `Grid[Set[Tile]]` with `toCandidates`:
   *
   * - a damaged tile `.` starts with all six shapes;
   * - a known trace or `#` starts with just itself.
   *
   * It also computes `total`, the number of non-obstruction tiles. The
   * finished loop must be exactly that long, because every trace has to be
   * on it.
   *
   * **2. `narrow`: local consistency**
   *
   * `possible(p, tile)` asks whether a shape at `p` can still fit its four
   * neighbours. For each direction, the neighbour must have at least one
   * candidate that agrees:
   *
   * - if the shape connects that way, some neighbour candidate must connect back;
   * - if it does not, some neighbour candidate must stay closed on that side.
   *
   * Off-board positions count as `#`, which never connects.
   *
   * `narrow()` runs this as a worklist:
   *
   * 1. Take a position and drop every candidate that is not `possible`.
   * 2. If nothing was dropped, move on.
   * 3. If something was dropped, put the tile and its four neighbours back on the
   *    list (`around(p)`), since they may now lose candidates too.
   * 4. If a tile ends up with no candidates, return `None`: this branch is
   *    contradictory.
   *
   * This is part 1's deduction made incremental: only tiles near a change are
   * re-checked, instead of sweeping the whole 140×140 grid each round.
   *
   * **3. `circuit`: the "one loop" rule**
   *
   * Local consistency alone would accept several small separate loops.
   * `circuit(total)` catches that.
   *
   * It first computes `links`: for each tile, the directions that all its remaining
   * candidates share. Those connections are certain, even if the exact shape is not.
   * After narrowing, a certain link is certain from both sides, so the certain links
   * form chains.
   *
   * - **Open paths.**
   *   A tile with exactly one certain link is the end of a chain. `walk` follows the
   *   chain to its other end `b`, counting steps and marking tiles as `seen`.
   *   - If the ends `a` and `b` are adjacent and the chain is shorter than `total`,
   *     joining them directly would close a loop too early.
   *   - That link is recorded as `blocked`.
   *   - `steps >= 2` excludes a chain of just two tiles, whose ends are already
   *     joined by the chain itself.
   * - **Closed loops.**
   *   A tile with two certain links that was not seen from an endpoint must sit on
   *   an already closed loop. `walk` goes round it once:
   *   - length equal to `total` gives `Closed`, the solution;
   *   - anything shorter gives `Broken`, a sub-loop that can never be fixed.
   * - **Otherwise.**
   *   The result is `Open(blocked)`.
   *
   * **4. `complete`: putting it together**
   *
   * `complete` narrows first, then acts on the circuit state:
   *
   * | State                       | Action                                              |
   * | ---                         | ---                                                 |
   * | `Broken`                    | Return `None`, so the caller backtracks.            |
   * | `Closed`                    | Return the grid; every tile has two certain links,  |
   * |                             | so exactly one shape each.                          |
   * | `Open` with blocked links   | Remove the candidates that would make those links,  |
   * |                             | then recurse, re-narrowing only around the affected |
   * |                             | tiles. This is deduction, not a guess.              |
   * | `Open` with nothing blocked | Guess: pick the undecided tile with the fewest      |
   * |                             | candidates and try each shape in turn.              |
   *
   * The guess step uses a lazy iterator with `nextOption()`, so it is a depth-first
   * search that stops at the first shape leading to a solution. A wrong guess surfaces
   * as `None` from `narrow` or as `Broken`, and the next shape is tried.
   *
   * **5. Why it is fast enough**
   *
   * Guessing happens only when both kinds of deduction are exhausted. Each guess triggers a
   * cascade of narrowing and often new blocked links. Choosing the tile with the fewest
   * candidates keeps the branching small.
   *
   * At the end, `solve2` converts the solved candidates with `toBoard` and reuses
   * part 1's `printTime`.
   */

  override lazy val answer2: Long = solve2(board)
