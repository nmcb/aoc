package nmcb

import nmcb.*
import nmcb.pos.{*, given}
import nmcb.Paths.*
import org.scalatest.funsuite.AnyFunSuite

val weighted: Map[Int, Vector[(Int, Int)]] = Map(
  0 -> Vector(1 -> 4, 2 -> 1),
  1 -> Vector(3 -> 1),
  2 -> Vector(1 -> 2, 3 -> 5),
  3 -> Vector(4 -> 3),
  4 -> Vector.empty,
  5 -> Vector(0 -> 1)
)

val input =
  """.###...
    |.##..#.
    |....#..
    |...#..#
    |..#..#.
    |..#.#..
    |#.#....
    """.stripMargin

val shortest =
  """O###OOO
    |O##OO#O
    |OOOO#OO
    |...#OO#
    |..#OO#.
    |..#O#..
    |#.#OOOO
    |""".stripMargin.trim

class TestPaths extends AnyFunSuite:

  test("Paths.dijkstra on grid"):
    val grid   = Grid.fromString(input)
    val search = dijkstra[Pos, Int](grid.minPos, n => n.adjointWithinGrid(grid, _.element == '.', _.adjoint4).map(_ -> 1), _ == grid.maxPos)
    val output = search.path.foldLeft(grid)(_.updated(_, 'O')).asString

    assertResult(expected = shortest)(output)

  test("Paths.reachable on grid"):
    val grid    = Grid.fromString(input)
    val cluster = grid.findAll('.')
    val flood   = reachable(grid.minPos, _.adjointWithinGrid(grid, _.element == '.', _.adjoint4))

    assertResult(expected = cluster)(flood)

  test("Paths.bfs"):
    val search = bfs(0, n => weighted(n).map(_._1), _ == 4)

    assertResult(expected = Some(4))(search.target)
    assertResult(expected = Some(3))(search.distance)
    assertResult(expected = Some(1))(search.distanceTo(1))
    assertResult(expected = Vector(0, 1, 3, 4))(search.path)

  test("Paths.dijkstra with early stop"):
    val search = dijkstra[Int, Int](0, n => weighted(n), _ == 4)

    assertResult(expected = Some(4))(search.target)
    assertResult(expected = Some(7))(search.distance)
    assertResult(expected = Vector(0, 2, 1, 3, 4))(search.path)

  test("Paths.dijkstra full search"):
    val search = dijkstra[Int, Int](0, n => weighted(n))

    assertResult(expected = None)(search.target)
    assertResult(expected = Some(3))(search.distanceTo(1))
    assertResult(expected = Some(4))(search.distanceTo(3))
    assertResult(expected = None)(search.distanceTo(5))

  test("Paths.aStar agrees with dijkstra"):
    val dijkstraSearch = dijkstra[Int, Int](0, n => weighted(n), _ == 4)
    val aStarSearch    = aStar[Int, Int](0, n => weighted(n), n => if n == 4 then 0 else 1, _ == 4)

    assertResult(expected = dijkstraSearch.distance)(aStarSearch.distance)
    assertResult(expected = dijkstraSearch.path)(aStarSearch.path)

  test("Paths unreachable target"):
    val dijkstraSearch = dijkstra[Int, Int](0, n => weighted(n), _ == 5)
    val bfsSearch      = bfs(0, n => weighted(n).map(_._1), _ == 5)

    assertResult(expected = None)(dijkstraSearch.distance)
    assertResult(expected = Vector.empty)(dijkstraSearch.path)
    assertResult(expected = None)(bfsSearch.distance)
    assertResult(expected = Vector.empty)(bfsSearch.path)

  test("Paths.reachable"):
    val cluster = reachable(0, n => weighted(n).map(_._1))

    assertResult(expected = Set(0, 1, 2, 3, 4))(cluster)

  test("Paths.dijkstra with long costs"):
    val search = dijkstra[Int, Long](0, n => weighted(n).map((to, w) => to -> (w.toLong * 10_000_000_000L)), _ == 4)

    assertResult(expected = Some(70_000_000_000L))(search.distance)
