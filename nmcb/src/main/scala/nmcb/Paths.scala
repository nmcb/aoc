package nmcb

import scala.annotation.*
import scala.collection.mutable
import scala.math.Numeric.Implicits.*
import scala.math.Ordering.Implicits.*

final case class Paths[A, N](start: A, target: Option[A], distances: Map[A, N], parents: Map[A, (A, N)])(using Numeric[N]):

  def distanceTo(node: A): Option[N] =
    distances.get(node)

  def distance: Option[N] =
    target.flatMap(distanceTo)

  def pathTo(node: A): Vector[A] =
    @tailrec
    def build(node: A, nodes: List[A] = Nil): List[A] =
      parents.get(node) match
        case Some((from, _)) => build(from, node :: nodes)
        case None => node :: nodes

    if distances.contains(node) then build(node).toVector else Vector.empty

  def path: Vector[A] =
    target.map(pathTo).getOrElse(Vector.empty)

object Paths:

  /** breadth first search with `Int` unit distances, stops when a node satisfying `isTarget` is reached */
  def bfs[A](start: A, neighbours: A => IterableOnce[A], isTarget: A => Boolean = (_: A) => false): Paths[A, Int] =
    val distances = mutable.Map(start -> 0)
    val parents   = mutable.Map.empty[A, (A, Int)]
    val queue     = mutable.Queue(start)

    var target: Option[A] = None

    while target.isEmpty && queue.nonEmpty do
      val node = queue.dequeue()
      if isTarget(node) then
        target = Some(node)
      else
        neighbours(node).iterator.foreach: next =>
          if !distances.contains(next) then
            distances(next) = distances(node) + 1
            parents(next)   = (node, 1)
            queue.enqueue(next)
    Paths(start, target, distances.toMap, parents.toMap)

  /** a* search where `heuristic` estimates the remaining cost to reach a target, it is lower-bounded by zero for plain dijkstra */
  def aStar[A, N](start: A, neighbours: A => IterableOnce[(A, N)], heuristic: A => N, isTarget: A => Boolean = (_: A) => false)(using N : Numeric[N]): Paths[A, N] =

    type Work            = (estimation: N, weight: N, node: A)
    given Ordering[Work] = Ordering.by[Work, N](_.estimation).reverse

    val distances        = mutable.Map(start -> N.zero)
    val parents          = mutable.Map.empty[A, (A, N)]
    val queue            = mutable.PriorityQueue.empty[Work]

    queue.enqueue((estimation = heuristic(start), weight = N.zero, node = start))

    var target: Option[A] = None

    while target.isEmpty && queue.nonEmpty do
      val (_, weight, node) = queue.dequeue()
      if !(weight > distances(node)) then
        if isTarget(node) then
          target = Some(node)
        else
          neighbours(node).iterator.foreach: (next, cost) =>
            val candidate = weight + cost
            if !distances.contains(next) || candidate < distances(next) then
              distances(next) = candidate
              parents(next)   = (node, cost)
              queue.enqueue((estimation = candidate + heuristic(next), weight = candidate, node = next))
    Paths(start, target, distances.toMap, parents.toMap)

  /** dijkstra search, stops when a node satisfying `isTarget` is reached */
  def dijkstra[A, N](start: A, neighbours: A => IterableOnce[(A, N)], isTarget: A => Boolean = (_: A) => false)(using N: Numeric[N]): Paths[A, N] =
    aStar(start, neighbours, _ => N.zero, isTarget)

  /** breadth first flooding */
  def reachable[A](start: A, neighbours: A => IterableOnce[A]): Set[A] =
    bfs(start, neighbours).distances.keySet

  /** breadth first full search, `f` either yields a result or remaining nodes to traverse */
  def bfs[A, B](a: A)(f: A => Either[Set[A], B]): Vector[B] =
    val results = mutable.ArrayBuffer.empty[B]
    val queue   = mutable.Queue(a)
    while queue.nonEmpty do
      f(queue.dequeue()) match
        case Right(result)    => results += result
        case Left(neighbours) => queue.enqueueAll(neighbours)
    results.toVector
