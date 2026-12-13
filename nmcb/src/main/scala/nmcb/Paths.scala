package nmcb

import scala.annotation.*
import scala.collection.mutable

object Paths:

  final case class Search[A, N](start: A, target: Option[A], distances: Map[A, N], parents: Map[A, (A, N)]):

    def distanceTo(node: A): Option[N] =
      distances.get(node)

    def distance: Option[N] =
      target.flatMap(distanceTo)

    def pathTo(node: A): Vector[A] =
      @tailrec
      def build(node: A, nodes: List[A] = Nil): List[A] =
        parents.get(node) match
          case Some((from, _)) => build(from, node :: nodes)
          case None            => node :: nodes
      if distances.contains(node) then build(node).toVector else Vector.empty

    def path: Vector[A] =
      target.map(pathTo).getOrElse(Vector.empty)

  /** breadth first search with unit distances, stops when a node satisfying `isTarget` is reached */
  def bfs[A](start: A, neighbours: A => IterableOnce[A], isTarget: A => Boolean = (_: A) => false): Search[A, Int] =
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
            parents(next) = (node, 1)
            queue.enqueue(next)
    Search(start, target, distances.toMap, parents.toMap)

  /** a* search where `heuristic` estimates the remaining cost to reach a target, it is lower-bounded by zero for plain dijkstra */
  def aStar[A, N](start: A, neighbours: A => IterableOnce[(A, N)], heuristic: A => N, isTarget: A => Boolean = (_: A) => false)(using num: Numeric[N]): Search[A, N] =
    val distances = mutable.Map(start -> num.zero)
    val parents   = mutable.Map.empty[A, (A, N)]
    val queue     = mutable.PriorityQueue.empty[(N, N, A)](using Ordering.by[(N, N, A), N](_._1)(using num).reverse)
    queue.enqueue((heuristic(start), num.zero, start))
    var target: Option[A] = None
    while target.isEmpty && queue.nonEmpty do
      val (_, weight, node) = queue.dequeue()
      if !num.gt(weight, distances(node)) then
        if isTarget(node) then
          target = Some(node)
        else
          neighbours(node).iterator.foreach: (next, cost) =>
            val candidate = num.plus(weight, cost)
            if !distances.contains(next) || num.lt(candidate, distances(next)) then
              distances(next) = candidate
              parents(next) = (node, cost)
              queue.enqueue((num.plus(candidate, heuristic(next)), candidate, next))
    Search(start, target, distances.toMap, parents.toMap)

  /** dijkstra search, stops when a node satisfying `isTarget` is reached */
  def dijkstra[A, N](start: A, neighbours: A => IterableOnce[(A, N)], isTarget: A => Boolean = (_: A) => false)(using num: Numeric[N]): Search[A, N] =
    aStar(start, neighbours, _ => num.zero, isTarget)

  /** breadth first flooding */
  def reachable[A](start: A, neighbours: A => IterableOnce[A]): Set[A] =
    bfs(start, neighbours).distances.keySet

  /** breadth first search, `f` either yields a result or remaining nodes to traverse */
  def bfs[A, B](a: A)(f: A => Either[Set[A], B]): Vector[B] =
    val results = mutable.ArrayBuffer.empty[B]
    val queue   = mutable.Queue(a)
    while queue.nonEmpty do
      f(queue.dequeue()) match
        case Right(result)    => results += result
        case Left(neighbours) => queue.enqueueAll(neighbours)
    results.toVector
