package aoc2018

import nmcb.*
import nmcb.predef.*

import scala.annotation.*
import scala.collection.immutable.SortedMap

object Day07 extends AoC:

  def solve[A](edges: Vector[(A, A)], timer: A => Int, parallelization: Int)(using Ordering[A]): (Int, Vector[A]) =

    case class Work(queue: SortedMap[A, Int] = SortedMap.empty, workers: SortedMap[A, Int] = SortedMap.empty):

      def isDone: Boolean = queue.isEmpty && workers.isEmpty

      def tick(schedule: Vector[A]): (Vector[A], Work) =
        val work         = queue ++ schedule.map(a => a -> timer(a))
        val (add, rest)  = work.splitAt(parallelization - workers.size)
        val (done, todo) = (workers ++ add).map((c, t) => (c, t - 1)).partition((_, t) => t == 0)
        (done.keys.toVector, Work(queue = rest, workers = todo))

    @tailrec
    def loop(
      dependencies: SortedMap[A, Set[A]],
      time: Int       = 0,
      work: Work      = Work(),
      done: Vector[A] = Vector.empty
    ): (Int, Vector[A]) =

      if dependencies.isEmpty && work.isDone then
        (time, done)
      else
        val (leaves, branches)   = dependencies.partition((_,ds) => ds.isEmpty)
        val (processed, working) = work.tick(leaves.keys.toVector)
        val next                 = branches.map((node,ds) => node -> (ds -- processed))
        loop(next, time + 1, working, done :++ processed)

    val dependencies: SortedMap[A, Set[A]] =
      edges.foldLeft(SortedMap.empty[A, Set[A]]): (result, e) =>
        result
          .updated(e.left , result.getOrElse(e.left, Set.empty))
          .updated(e.right, result.getOrElse(e.right, Set.empty) + e.left)

    loop(dependencies)

  val steps: Vector[(Char,Char)] =
    lines.collect:
      case s"Step $first must be finished before step $second can begin." => (first.head, second.head)

  override lazy val answer1: String = solve(steps, timer = _ => 1, parallelization = 1).right.mkString("")
  override lazy val answer2: Int    = solve(steps, timer = _.toInt - 4, parallelization = 5).left
