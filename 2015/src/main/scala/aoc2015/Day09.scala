package aoc2015

import nmcb.*
import nmcb.predef.*

object Day09 extends AoC:

  /**
   * Part 1:
   *
   * Every year, Santa manages to deliver all of his presents in a single night.
   *
   * This year, however, he has some new locations to visit; his elves have
   * provided him the distances between every pair of locations. He can start
   * and end at any two (different) locations he wants, but he must visit each
   * location exactly once. What is the shortest distance he can travel to
   * achieve this?
   *
   * For example, given the following distances:
   *
   * - London to Dublin = 464
   * - London to Belfast = 518
   * - Dublin to Belfast = 141
   *
   * The possible routes are therefore:
   *
   * - Dublin -> London -> Belfast = 982
   * - London -> Dublin -> Belfast = 605
   * - London -> Belfast -> Dublin = 659
   * - Dublin -> Belfast -> London = 659
   * - Belfast -> Dublin -> London = 605
   * - Belfast -> London -> Dublin = 982
   *
   * The shortest of these is London -> Dublin -> Belfast = 605, and so the
   * answer is 605 in this example.
   *
   * What is the distance of the shortest route?
   */

  type Node = String
  type Edge = (source: Node, target: Node, distance: Int)

  val edges: Vector[Edge] =
    lines.flatMap:
      case s"""$source to $target = $distance""" =>
        Vector((source, target, distance.toInt), (target, source, distance.toInt))

  def distance(edges: Vector[Edge], source: Node, target: Node): Int =
    edges.findFirst(e => e.source == source && e.target == target).distance

  def solve(edges: Vector[Edge]): Vector[Int] =
    edges
      .map(_.source)
      .distinct
      .permutations
      .map(_.sliding(2).foldLeft(0)((result, route) => result + distance(edges, route(0), route(1))))
      .toVector

  override lazy val answer1: Int = solve(edges).min

  /**
   * Part 2:
   *
   * The next year, just to show off, Santa decides to take the route with the
   * longest distance instead.
   *
   * He can still start and end at any two (different) locations he wants, and
   * he still must visit each location exactly once.
   *
   * For example, given the distances above, the longest route would be 982 via
   * (for example) Dublin -> London -> Belfast.
   *
   * What is the distance of the longest route?
   */

  override lazy val answer2: Int = solve(edges).max
