package aoc2022

import nmcb.*

import scala.collection.parallel.CollectionConverters.*

object Day19 extends AoC:

  val blueprints: Vector[Blueprint] =
    lines.map(Blueprint.fromString)

  case class Blueprint(
    index:                  Int,
    oreRobotCost:           Int,
    clayRobotCost:          Int,
    obsidianRobotCostOre:   Int,
    obsidianRobotCostClay:  Int,
    geodeRobotCostOre:      Int,
    geodeRobotCostObsidian: Int
  ):
    val maxRobotCostOre: Int =
      Vector(oreRobotCost, clayRobotCost, obsidianRobotCostOre, geodeRobotCostOre).max

  object Blueprint:

    def fromString(s: String): Blueprint =
      s match
        case s"""Blueprint ${nr}: Each ore robot costs ${c1} ore. Each clay robot costs ${c2} ore. Each obsidian robot costs ${c3} ore and ${c4} clay. Each geode robot costs ${c5} ore and ${c6} obsidian.""" =>
          Blueprint(
            index                  = nr.toInt,
            oreRobotCost           = c1.toInt,
            clayRobotCost          = c2.toInt,
            obsidianRobotCostOre   = c3.toInt,
            obsidianRobotCostClay  = c4.toInt,
            geodeRobotCostOre      = c5.toInt,
            geodeRobotCostObsidian = c6.toInt
          )

  /**
   * Depth first search which jumps from robot build to robot build, instead of simulating every minute.
   *
   * - We never build more robots of a material than we can spend of that material per minute.
   * - Geodes are counted when their robot is built, i.e. for all of the time remaining.
   * - We prune when building a geode robot every remaining minute can't improve on the best found.
   */
  def simulate(blueprint: Blueprint, timeLimit: Int): Int =
    import blueprint.*

    var best = 0

    /** minutes to wait until given cost can be paid, or a large number if it never can */
    inline def wait(cost: Int, stash: Int, robots: Int): Int =
      if stash >= cost then 0
      else if robots == 0 then 1000
      else (cost - stash + robots - 1) / robots

    def loop(time: Int, ore: Int, clay: Int, obsidian: Int, oreRobots: Int, clayRobots: Int, obsidianRobots: Int, geodes: Int): Unit =
      if geodes > best then best = geodes
      if geodes + time * (time - 1) / 2 > best then

        // geode robot
        if obsidianRobots > 0 then
          val elapsed = math.max(wait(geodeRobotCostOre, ore, oreRobots), wait(geodeRobotCostObsidian, obsidian, obsidianRobots)) + 1
          val left    = time - elapsed
          if left > 0 then
            loop(
              time           = left,
              ore            = ore + elapsed * oreRobots - geodeRobotCostOre,
              clay           = clay + elapsed * clayRobots,
              obsidian       = obsidian + elapsed * obsidianRobots - geodeRobotCostObsidian,
              oreRobots      = oreRobots,
              clayRobots     = clayRobots,
              obsidianRobots = obsidianRobots,
              geodes         = geodes + left
            )

        // obsidian robot
        if clayRobots > 0 && obsidianRobots < geodeRobotCostObsidian then
          val elapsed = math.max(wait(obsidianRobotCostOre, ore, oreRobots), wait(obsidianRobotCostClay, clay, clayRobots)) + 1
          val left    = time - elapsed
          if left > 1 then
            loop(
              time           = left,
              ore            = ore + elapsed * oreRobots - obsidianRobotCostOre,
              clay           = clay + elapsed * clayRobots - obsidianRobotCostClay,
              obsidian       = obsidian + elapsed * obsidianRobots,
              oreRobots      = oreRobots,
              clayRobots     = clayRobots,
              obsidianRobots = obsidianRobots + 1,
              geodes         = geodes
            )

        // clay robot
        if clayRobots < obsidianRobotCostClay then
          val elapsed = wait(clayRobotCost, ore, oreRobots) + 1
          val left    = time - elapsed
          if left > 2 then
            loop(
              time           = left,
              ore            = ore + elapsed * oreRobots - clayRobotCost,
              clay           = clay + elapsed * clayRobots,
              obsidian       = obsidian + elapsed * obsidianRobots,
              oreRobots      = oreRobots,
              clayRobots     = clayRobots + 1,
              obsidianRobots = obsidianRobots,
              geodes         = geodes
            )

        // ore robot
        if oreRobots < maxRobotCostOre then
          val elapsed = wait(oreRobotCost, ore, oreRobots) + 1
          val left    = time - elapsed
          if left > 1 then
            loop(
              time           = left,
              ore            = ore + elapsed * oreRobots - oreRobotCost,
              clay           = clay + elapsed * clayRobots,
              obsidian       = obsidian + elapsed * obsidianRobots,
              oreRobots      = oreRobots + 1,
              clayRobots     = clayRobots,
              obsidianRobots = obsidianRobots,
              geodes         = geodes
            )

    loop(time = timeLimit, ore = 0, clay = 0, obsidian = 0, oreRobots = 1, clayRobots = 0, obsidianRobots = 0, geodes = 0)
    best


  override lazy val answer1: Int = blueprints.par.map(print => simulate(print, 24) * print.index).sum
  override lazy val answer2: Int = blueprints.take(3).par.map(print => simulate(print, 32)).product
