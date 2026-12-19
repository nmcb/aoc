package aoc2015

import nmcb.*
import nmcb.predef.*

object Day14 extends AoC:

  /**
   * Part 1:
   *
   * This year is the Reindeer Olympics! Reindeer can fly at high speeds, but
   * must rest occasionally to recover their energy. Santa would like to know
   * which of his reindeer is fastest, and so he has them race.
   *
   * Reindeer can only either be flying (always at their top speed) or resting
   * (not moving at all), and always spend whole seconds in either state.
   *
   * For example, suppose you have the following Reindeer:
   *
   * - Comet can fly 14 km/s for 10 seconds, but then must rest for 127 seconds.
   * - Dancer can fly 16 km/s for 11 seconds, but then must rest for 162 seconds.
   *
   * After one second, Comet has gone 14 km, while Dancer has gone 16 km. After
   * ten seconds, Comet has gone 140 km, while Dancer has gone 160 km. On the
   * eleventh second, Comet begins resting (staying at 140 km), and Dancer
   * continues on for a total distance of 176 km. On the 12th second, both
   * reindeer are resting. They continue to rest until the 138th second, when
   * Comet flies for another ten seconds. On the 174th second, Dancer flies for
   * another 11 seconds.
   *
   * In this example, after the 1000th second, both reindeer are resting, and
   * Comet is in the lead at 1120 km (poor Dancer has only gotten 1056 km by that
   * point). So, in this situation, Comet would win (if the race ended at 1000
   * seconds).
   *
   * Given the descriptions of each reindeer (in your puzzle input), after
   * exactly 2503 seconds, what distance has the winning reindeer travelled?
   */

  case class Deer(name: String, velocity: Int, flyTime: Int, restTime: Int)

  object Deer:
    def fromString(line: String): Deer =
      line match
        case s"$name can fly $speed km/s for $fly seconds, but then must rest for $rest seconds." =>
          Deer(name, speed.toInt, fly.toInt, rest.toInt)

  enum Timer(val time: Int):
    case  FlyTime(override val time: Int) extends Timer(time)
    case RestTime(override val time: Int) extends Timer(time)

  import Timer.*
    
  case class Race(state: Vector[(Deer, Timer, Int)], scores: Map[Deer, Int]):
    
    lazy val maxDistance: Int =
      state.map((_, _, distance) => distance).max

    lazy val lead: Vector[Deer] =
      state.filter((_, _, distance) => distance == maxDistance).map((deer, _, _) => deer)

    lazy val maxScore: Int =
      scores.values.max

    def race: Race =
      copy(
        state = state.map: (deer, timer, distance) =>
          timer match
            case  FlyTime(t) if t < deer.flyTime  => ( deer,  FlyTime(t + 1), distance + deer.velocity )
            case  FlyTime(_)                      => ( deer, RestTime(    1), distance                 )
            case RestTime(t) if t < deer.restTime => ( deer, RestTime(t + 1), distance                 )
            case RestTime(_)                      => ( deer,  FlyTime(    1), distance + deer.velocity )
      )

    def withScore: Race =
      copy(
        scores = lead.foldLeft(scores): (scores, winning) =>
          scores.updatedWith(winning):
            case Some(s) => Some(s + 1)
            case None    => Some(    1)
      )

  object Race:

    def start(deer: Vector[Deer]): Race =
      Race(
        state  = deer.map(d => (d, FlyTime(0), 0)),
        scores = Map.empty
      )

  val deer: Vector[Deer] = lines.map(Deer.fromString)

  override lazy val answer1: Int = Iterator.iterate(Race.start(deer))(_.race).nth(2503).maxDistance

  /**
   * Part 2:
   *
   * Seeing how reindeer move in bursts, Santa decides he's not pleased with
   * the old scoring system.
   *
   * Instead, at the end of each second, he awards one point to the reindeer
   * currently in the lead. (If there are multiple reindeer tied for the lead,
   * they each get one point.) He keeps the traditional 2503 second time limit,
   * of course, as doing otherwise would be entirely ridiculous.
   *
   * Given the example reindeer from above, after the first second, Dancer is
   * in the lead and gets one point. He stays in the lead until several seconds
   * into Comet's second burst: after the 140th second, Comet pulls into the
   * lead and gets his first point. Of course, since Dancer had been in the
   * lead for the 139 seconds before that, he has accumulated 139 points by the
   * 140th second.
   *
   * After the 1000th second, Dancer has accumulated 689 points, while poor
   * Comet, our old champion, only has 312. So, with the new scoring system,
   * Dancer would win (if the race ended at 1000 seconds).
   *
   * Again given the descriptions of each reindeer (in your puzzle input),
   * after exactly 2503 seconds, how many points does the winning reindeer
   * have?
   */

  override lazy val answer2: Int = Iterator.iterate(Race.start(deer))(_.race.withScore).nth(2503).maxScore
