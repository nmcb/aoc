package aoc2024

import nmcb.*
import nmcb.predef.*
import nmcb.pos.{*, given}

import scala.annotation.*

object Day12 extends AoC:

  type Tree   = Char
  type Fence  = (Pos, Dir)
  type Fences = Set[Fence]

  extension (f: Fence)
    def pos: Pos = f._1
    def dir: Dir = f._2

    def adjacentTo(p: Pos): Boolean =
      (f.pos step f.dir) == p

    def containsAdjacentTo(ps: Set[Pos]): Boolean =
      ps.exists(f.adjacentTo)

  extension (fences: Fences)
    def add(pos: Pos): Fences =
      val keep = fences.filterNot(_.adjacentTo(pos))
      val add  = Fences.around(pos).filterNot(_.containsAdjacentTo(fences.map(_.pos)))
      keep ++ add


  object Fences:
    def around(pos: Pos): Fences =
      Set((pos, N), (pos, E), (pos, S), (pos, W))

  case class Region(tree: Tree, plots: Set[Pos], fences: Fences):

    def area: Int =
      plots.size

    def fencesLength: Int =
      fences.size

    def fencesSides: Int =

      def countSides(positions: Set[Int]): Int =
        @tailrec
        def loop(l: Vector[Int], last: Option[Int] = None, result: Int = 0): Int =
          l.runtimeChecked match
            case Vector()                       => result
            case h +: t if last.contains(h - 1) => loop(t, Some(h), result)
            case h +: t                         => loop(t, Some(h), result + 1)
        loop(positions.toVector.sorted)

      def fencePositions(d: Dir, p: Map[Dir, Set[Pos]], g: Pos => Int, f: Pos => Int): Map[Int, Set[Int]] =
        p.get(d).map(_.groupMap(g)(f)).getOrElse(sys.error(s"no fence: $d"))

      val fence = fences.groupMap(_.right)(_.left)
      val n = fencePositions(N, fence, _.y, _.x)
      val e = fencePositions(E, fence, _.x, _.y)
      val s = fencePositions(S, fence, _.y, _.x)
      val w = fencePositions(W, fence, _.x, _.y)

      List(n, e, s, w).foldLeft(0): (total, groupedFencePositions) =>
        total + groupedFencePositions.foldLeft(0):
          case (sides, (_, alignedFencePositions)) =>
            sides + countSides(alignedFencePositions)

    def fencePrize: Int =
      area * fencesLength

    def fencePrizeWithBulkDiscount: Int =
      area * fencesSides

    def add(p: Pos): Region =
      copy(plots = plots + p, fences = fences.add(p))

    def contains(p: Pos): Boolean =
      plots.contains(p)


  extension (trees: Grid[Tree])

    def regionOf(pos: Pos): Region =
      val tree = trees.get(pos)

      @tailrec
      def loop(todo: Set[Pos], region: Region): Region =
        if todo.isEmpty then
          region
        else
          val pos  = todo.head
          val rest = todo.tail
          if !region.contains(pos) && trees.contains(pos, tree) then
            loop(rest ++ pos.adjointWithinGrid(trees, (p, _) => !region.contains(p)), region.add(pos))
          else
            loop(rest, region)

      val region = Region(tree, Set(pos), fences = Fences.around(pos))
      loop(pos.adjointWithinGrid(trees, _ => true), region)

    def regions: Vector[Region] =
      
      @tailrec
      def loop(todo: Set[Pos], visited: Set[Pos] = Set.empty, result: Vector[Region] = Vector.empty): Vector[Region] =
        if todo.isEmpty then
          result
        else
          val pos  = todo.head
          val rest = todo.tail
          if visited.contains(pos) then
            loop(rest, visited, result)
          else
            val region = trees.regionOf(pos)
            loop(rest, visited = visited ++ region.plots, result :+ region)

      loop(trees.positions)

  val garden: Grid[Tree] = Grid.fromLines(lines)

  override lazy val answer1: Long = garden.regions.map(_.fencePrize).sum
  override lazy val answer2: Long = garden.regions.map(_.fencePrizeWithBulkDiscount).sum
