package aoc2026

import nmcb.*
import nmcb.pos.*

object Day12 extends AoC:

  /**
   * Part 1:
   *
   * At long last, the very long train rolls into the station outside Santa's
   * workshop. The only thing left to do is to bring all the supplies you've
   * collected inside. One of the workshop Elves asks if you could please
   * just bring everything to the receiving department in the back of the
   * workshop so that it can be sorted.
   *
   * Before you can grab anything from the train, another Elf hands you a
   * schematic of the workshop (your puzzle input). The fact that it's a
   * schematic and not a map is already cause for concern; apparently,
   * you can't actually run an operation of this scale in a normal workshop,
   * and so some recent discoveries in space-warping technology have been
   * implemented.
   *
   * The schematic describes different types of rooms; each room type has a
   * single-character name and can be deployed any number of times in either
   * recursive mode (shown first after each room name) or mundane mode
   * (shown second after each room name).
   *
   * A room deployed in recursive mode acts like a template which is
   * automatically filled with other rooms. The diagram consists of a square
   * grid of characters; each character corresponds to the name of a type of
   * room to deploy in that position.
   *
   * A room deployed in mundane mode takes on the shape shown in the second
   * diagram below the room's name. The diagram consists of a square grid of
   * either walls (#) or empty space (.). Every room deployed in mundane
   * mode has a single opening along each of its four outer walls; these act
   * as doorways through which adjacent rooms can be accessed.
   *
   * For example:
   *
   * Room "T":
   *
   * 92tt9
   * 2929t
   * TTt2T
   * ttt29
   * 99t9t
   *
   * ##.##
   * ##..#
   * ..#..
   * #...#
   * ##.##
   *
   *
   * Room "t":
   *
   * t9tt9
   * 9t2tt
   * t9t9t
   * tt22t
   * 9tt29
   *
   * ##.##
   * ##..#
   * ..#..
   * #..##
   * ##.##
   *
   *
   * Room "9":
   *
   * 92229
   * ttt9t
   * t2ttt
   * t9t29
   * 9tt9t
   *
   * ##.##
   * ###.#
   * ..#..
   * #.###
   * ##.##
   *
   *
   * Room "2":
   *
   * 92299
   * 222t2
   * 222t2
   * 9t222
   * 29229
   *
   * ##.##
   * #..##
   * ..#..
   * ##..#
   * ##.##
   *
   * In both this example and your actual input, the entire workshop consists of
   * a single instance of room T (room names are case-sensitive) deployed in
   * recursive mode.
   *
   * If you were to immediately deploy (in mundane mode) each room requested by
   * room T, room T's 5x5 map of room names would expand into a 25x25 map of
   * walls and floors:
   *
   * ##.####.####.####.####.##
   * ###.##..####..###..####.#
   * ..#....#....#....#....#..
   * #.#####..##..###..###.###
   * ##.####.####.####.####.##
   * ##.####.####.####.####.##
   * #..#####.##..#####.###..#
   * ..#....#....#....#....#..
   * ##..##.#####..##.####..##
   * ##.####.####.####.####.##
   * ##.####.####.####.####.##
   * ##..###..###..##..####..#
   * ..#....#....#....#....#..
   * #...##...##..####..##...#
   * ##.####.####.####.####.##
   * ##.####.####.####.####.##
   * ##..###..###..##..#####.#
   * ..#....#....#....#....#..
   * #..###..###..####..##.###
   * ##.####.####.####.####.##
   * ##.####.####.####.####.##
   * ###.####.###..####.###..#
   * ..#....#....#....#....#..
   * #.####.####..###.####..##
   * ##.####.####.####.####.##
   *
   * You can enter the workshop by starting on any empty space in the leftmost
   * column. The receiving department in the back of the workshop can be
   * reached by ending on any empty space in the rightmost column. Because many
   * items from the train are quite heavy, you'll need to find the path that
   * takes the fewest steps; because many items from the train are quite bulky,
   * you can only step up, down, left, or right.
   *
   * In the above map, the fewest steps to start on the leftmost column and
   * reach the rightmost column is 40. One way to do that is marked here with
   * the starting position as S and each step taken as O:
   *
   * ##.####.####.####.####.##
   * ###.##..####..###..####.#
   * ..#....#....#....#....#..
   * #.#####..##..###..###.###
   * ##.####.####.####.####.##
   * ##.####.####.####.####.##
   * #..#####.##..#####.###..#
   * ..#....#....#....#....#..
   * ##..##.#####..##.####..##
   * ##.####.####.####.####.##
   * ##.####.####.####.####.##
   * ##..###..###..##..####..#
   * SO#OOOO#OOOO#....#OOOO#OO
   * #OOO##OOO##OO####OO##OOO#
   * ##.####.####O####O####.##
   * ##.####.####O####O####.##
   * ##..###..###OO##OO#####.#
   * ..#....#....#OOOO#....#..
   * #..###..###..####..##.###
   * ##.####.####.####.####.##
   * ##.####.####.####.####.##
   * ###.####.###..####.###..#
   * ..#....#....#....#....#..
   * #.####.####..###.####..##
   * ##.####.####.####.####.##
   *
   * However, this alone wouldn't give the workshop enough space. Instead,
   * you'll need to first perform recursive expansion.
   *
   * To perform recursive expansion, replace each room name in your current
   * map with an entire copy of that room deployed in recursive mode. Because
   * you start with a recursive deployment of room T, your initial map (before
   * any recursive expansions have been performed) consists of the first
   * diagram immediately below Room "T": in your schematic.
   *
   * So, in this example, you would start with this map:
   *
   * 92tt9
   * 2929t
   * TTt2T
   * ttt29
   * 99t9t
   *
   * After a single recursive expansion, you would have this much larger map:
   *
   * 9222992299t9tt9t9tt992229
   * ttt9t222t29t2tt9t2ttttt9t
   * t2ttt222t2t9t9tt9t9tt2ttt
   * t9t299t222tt22ttt22tt9t29
   * 9tt9t292299tt299tt299tt9t
   * 92299922299229992229t9tt9
   * 222t2ttt9t222t2ttt9t9t2tt
   * 222t2t2ttt222t2t2tttt9t9t
   * 9t222t9t299t222t9t29tt22t
   * 292299tt9t292299tt9t9tt29
   * 92tt992tt9t9tt99229992tt9
   * 2929t2929t9t2tt222t22929t
   * TTt2TTTt2Tt9t9t222t2TTt2T
   * ttt29ttt29tt22t9t222ttt29
   * 99t9t99t9t9tt292922999t9t
   * t9tt9t9tt9t9tt99229992229
   * 9t2tt9t2tt9t2tt222t2ttt9t
   * t9t9tt9t9tt9t9t222t2t2ttt
   * tt22ttt22ttt22t9t222t9t29
   * 9tt299tt299tt29292299tt9t
   * 9222992229t9tt992229t9tt9
   * ttt9tttt9t9t2ttttt9t9t2tt
   * t2tttt2tttt9t9tt2tttt9t9t
   * t9t29t9t29tt22tt9t29tt22t
   * 9tt9t9tt9t9tt299tt9t9tt29
   *
   * To get the final map, after all recursive expansions have been performed,
   * you will still need to perform the final step of deploying all rooms shown
   * in your map in mundane mode. In the above example, performing a single
   * recursive expansion leaves you with a 25x25 map; deploying all of those
   * rooms in mundane mode would then leave you with a 125x125 map! Merely the
   * top-left corner of that map is shown here:
   *
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.## -->
   * ###.##..###..###..#####.####.##..###..#####.####.###..####.###..###..#
   * ..#....#....#....#....#....#....#....#....#....#....#....#....#....#..
   * #.#####..###..###..##.####.#####..###..##.####.####..###.####..###..##
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   M
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   o
   * ##..###..###..####.###..##..###..###..####..##..#####.###..##..####..#   r
   * ..#....#....#....#....#....#....#....#....#....#....#....#....#....#..   e
   * #..###..###..###.####..####..###..###..##..####..##.####..####..##..##
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   m
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   a
   * ##..##..####..###..###..##..###..###..####..##..####..####.###..####.#   p
   * ..#....#....#....#....#....#....#....#....#....#....#....#....#....#..
   * #..####..##..###..###..####..###..###..##..####..##..###.####..###.###   t
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   h
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   i
   * ##..####.###..##..#####.####.###..##..###..###..####..###..##..###..##   s
   * ..#....#....#....#....#....#....#....#....#....#....#....#....#....#..
   * #..###.####..####..##.####.####..####..###..###..##..###..####..###..#   w
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   a
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   y
   * ###.###..###..####.###..##..#####.##..###..#####.####.###..###..##..##   !
   * ..#....#....#....#....#....#....#....#....#....#....#....#....#....#..
   * #.####..###..###.####..####..##.#####..###..##.####.####..###..####..#
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.## -->
   *
   * |                                                                    |
   * V                         More map this way!                         V
   *
   * Of course, this is still not enough space. Instead, you will need to start
   * with a recursive deployment of room T, perform a total of eight recursive
   * expansions, and then deploy every room in mundane mode.
   *
   * In this example, after no recursive expansions you would be left with a
   * 25x25 map, after one recursive expansion you would be left with a 125x125
   * map, but after all eight recursive expansions you would be left with a
   * 9765625x9765625 map!
   *
   * Merely the top-left corner of that massive map is shown here:
   *
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.## -->
   * ###.##..###..###..#####.####.##..###..#####.####.####.##..###..#####.#
   * ..#....#....#....#....#....#....#....#....#....#....#....#....#....#..
   * #.#####..###..###..##.####.#####..###..##.####.####.#####..###..##.###
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   M
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   o
   * ##..###..###..####.###..##..###..###..####..##..###..###..###..####..#   r
   * ..#....#....#....#....#....#....#....#....#....#....#....#....#....#..   e
   * #..###..###..###.####..####..###..###..##..####..###..###..###..##..##
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   m
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   a
   * ##..##..####..###..###..##..###..###..####..##..###..###..###..####..#   p
   * ..#....#....#....#....#....#....#....#....#....#....#....#....#....#..
   * #..####..##..###..###..####..###..###..##..####..###..###..###..##..##   t
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   h
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   i
   * ##..####.###..##..#####.####.###..##..###..###..#####.###..##..###..##   s
   * ..#....#....#....#....#....#....#....#....#....#....#....#....#....#..
   * #..###.####..####..##.####.####..####..###..###..##.####..####..###..#   w
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   a
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##   y
   * ###.###..###..####.###..##..#####.##..###..#####.##..#####.##..###..##   !
   * ..#....#....#....#....#....#....#....#....#....#....#....#....#....#..
   * #.####..###..###.####..####..##.#####..###..##.#####..##.#####..###..#
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.##
   * ##.####.####.####.####.####.####.####.####.####.####.####.####.####.## -->
   *
   * |                                                                    |
   * V                         More map this way!                         V
   *
   * Once you have your fully-expanded map, you need to find the fewest steps
   * required to get from any position in the leftmost column (the front door)
   * to any position in the rightmost column (the receiving department). In the
   * above example, this would take 19472200 steps.
   *
   * Start with a recursive deployment of room T, perform a total of eight
   * recursive expansions, and then deploy every room on your resulting map
   * in mundane mode. Then, what is the fewest steps required to get from any
   * empty space in the leftmost column to any empty space in the rightmost
   * column?
   */

  /** a doorway in the outer wall of a (possibly expanded) room, `offset` counts doorways along that wall */
  type Door = (dir: Dir, offset: Long)

  /** the fewest steps between all doorways of a room which are connected with each other through that room */
  type Distances = Map[Door, Map[Door, Long]]

  /** a doorway of the room at given position in a recursive diagram */
  type Node = (pos: Pos, door: Door)

  case class Room(recursive: Grid[Char], mundane: Grid[Char]):

    val size: Int = recursive.sizeX

    /** breadth first search through the mundane diagram */
    private def steps(from: Pos): Map[Pos, Long] =
      val found = collection.mutable.Map(from -> 0L)
      val queue = collection.mutable.Queue(from)
      while queue.nonEmpty do
        val current = queue.dequeue()
        for
          next <- current.adjWithinGrid(mundane, (_, c) => c == '.')
          if !found.contains(next)
        do
          found(next) = found(current) + 1
          queue.enqueue(next)
      found.toMap

    lazy val deployed: Distances =
      val open: Set[Pos] = mundane.findAll('.')
      val doors: Map[Door, Pos] =
        Map(
          (N, 0L) -> open.find(_.y == mundane.minPos.y).get,
          (S, 0L) -> open.find(_.y == mundane.maxPos.y).get,
          (W, 0L) -> open.find(_.x == mundane.minPos.x).get,
          (E, 0L) -> open.find(_.x == mundane.maxPos.x).get
        )
      connected:
        doors.map: (from, position) =>
          val found = steps(position)
          from -> (doors - from).collect:
            case (to, target) if found.contains(target) => to -> found(target)

    /** the distances of this room in recursive mode, given the distances of all rooms one expansion less deep */
    def expand(inner: Map[Char, Distances], width: Long): Distances =

      def outer(node: Node): Option[Door] =
        node.door.dir match
          case N if node.pos.y == recursive.minPos.y => Some((N, node.pos.x * width + node.door.offset))
          case S if node.pos.y == recursive.maxPos.y => Some((S, node.pos.x * width + node.door.offset))
          case W if node.pos.x == recursive.minPos.x => Some((W, node.pos.y * width + node.door.offset))
          case E if node.pos.x == recursive.maxPos.x => Some((E, node.pos.y * width + node.door.offset))
          case _                                     => None

      def neighbours(node: Node): Iterable[(Node, Long)] =
        val through = inner(recursive.peek(node.pos))(node.door).map((door, steps) => ((node.pos, door), steps))
        val next: Pos  = node.pos step node.door.dir
        val door: Door = (node.door.dir.opposite, node.door.offset)
        val across     = Option.when(recursive.peekOption(next).exists(name => inner(name).contains(door)))(((next, door), 1L))
        through ++ across

      def dijkstra(from: Node): Map[Node, Long] =
        given Ordering[(distance: Long, node: Node)] = Ordering.by[(distance: Long, node: Node), Long](_.distance).reverse

        val found = collection.mutable.Map(from -> 0L)
        val queue = collection.mutable.PriorityQueue((distance = 0L, node = from))

        while queue.nonEmpty do
          val (steps, node) = queue.dequeue()
          if steps == found(node) then
            for (next, cost) <- neighbours(node) if found.get(next).forall(_ > steps + cost) do
              found(next) = steps + cost
              queue.enqueue((steps + cost, next))
        found.toMap

      val nodes: Map[Node, Door] =
        val result =
          for
            (pos, name) <- recursive.elements
            door        <- inner(name).keys
            node         = (pos, door)
            out         <- outer(node)
          yield
            node -> out
        result.toMap

      connected:
        nodes.map: (from, door) =>
          val found = dijkstra(from)
          door -> (nodes - from).collect:
            case (to, target) if found.contains(to) => target -> found(to)

  /** doorways which lead nowhere can never be part of a path through a room */
  def connected(distances: Distances): Distances =
    distances.filter((_, reachable) => reachable.nonEmpty)

  val rooms: Map[Char, Room] =
    input
      .split("\n\n")
      .map(_.trim.linesIterator.toVector)
      .grouped(3)
      .map(group => group(0).head.charAt(6) -> Room(Grid.fromLines(group(1)), Grid.fromLines(group(2))))
      .toMap

  def solve1(rooms: Map[Char, Room], start: Char, expansions: Int): Long =
    val size = rooms(start).size
    val (distances, _) =
      (0 to expansions).foldLeft((rooms.view.mapValues(_.deployed).toMap, 1L)):
        case ((inner, width), _) => (rooms.view.mapValues(_.expand(inner, width)).toMap, width * size)
    val paths =
      for
        (from, reachable) <- distances(start) if from.dir == W
        (to, steps)       <- reachable if to.dir == E
      yield
        steps
    paths.min

  override lazy val answer1: Long = solve1(rooms, 'T', 8)

  /**
   * Part 2:
   *
   * As you walk through the rooms of the seemingly-endless workshop, you pass
   * Elves working at all sorts of different stations making all sorts of
   * different presents. It's a good thing you got here when you did; many of
   * them really do seem like they're running low on supplies.
   *
   * The Elves making the drum sets and weather books are almost out of thunder.
   *
   * The Elves making the candles and soaps are short on petrichor.
   *
   * The Elves making the science kits, computers, and magic wands are clearly
   * in need of more neutrinos, magic smoke, and pixie dust.
   *
   * The Elves making the dice for board games and tabletop role-playing games
   * seem certain that they have no more quantum uncertainty.
   *
   * The Elves making the very cool math and art projects are clearly lacking
   * enough parabolas and pi.
   *
   * There is even a group of Elves making fancy sensors, clocks, and memory
   * units out of their limited stash of time crystals!
   *
   * You and the Elves from the train finally reach the receiving department
   * after walking for what feels like forever. As you look around the
   * department, it seems like the one thing they have plenty of is Christmas
   * magic. You just need to deliver everything else.
   *
   * The Elves quickly distribute the supplies and resume work on this year's
   * Christmas presents; they'll be done in time for Santa to deliver them on
   * Christmas. You decide to go back and check out what some of those Elves
   * were making...
   *
   * Congratulations! You've finished every puzzle in Advent of Code 2026! I
   * hope you had as much fun solving them as I had making them for you. I'd
   * love to hear about your adventure; you can get in touch with me via
   * contact info on my website or through Bluesky or Mastodon.
   *
   * If you'd like to see more things like this in the future, please consider
   * supporting Advent of Code and sharing it with others.
   *
   * I've highlighted the Easter eggs in each puzzle, just in case you missed
   * any. Hover your mouse over them, and the Easter egg will appear.
   */
