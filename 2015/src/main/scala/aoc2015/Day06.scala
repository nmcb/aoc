package aoc2015

import nmcb.*
import nmcb.pos.*

object Day06 extends AoC:

  /**
   * Part 1:
   *
   * Because your neighbors keep defeating you in the holiday house decorating
   * contest year after year, you've decided to deploy one million lights in a
   * 1000x1000 grid.
   *
   * Furthermore, because you've been especially nice this year, Santa has
   * mailed you instructions on how to display the ideal lighting configuration.
   *
   * Lights in your grid are numbered from 0 to 999 in each direction; the lights
   * at each corner are at 0,0, 0,999, 999,999, and 999,0. The instructions
   * include whether to turn on, turn off, or toggle various inclusive ranges
   * given as coordinate pairs. Each coordinate pair represents opposite corners
   * of a rectangle, inclusive; a coordinate pair like 0,0 through 2,2 therefore
   * refers to 9 lights in a 3x3 square. The lights all start turned off.
   *
   * To defeat your neighbors this year, all you have to do is set up your lights
   * by doing the instructions Santa sent you in order.
   *
   * For example:
   *
   * - turn on 0,0 through 999,999 would turn on (or leave on) every light.
   * - toggle 0,0 through 999,0 would toggle the first line of 1000 lights,
   *   turning off the ones that were on, and turning on the ones that were off.
   * - turn off 499,499 through 500,500 would turn off (or leave off) the middle
   *   four lights.
   *
   * After following the instructions, how many lights are lit?
   */

  case class Task(inst: String, minPos: Pos, maxPos: Pos):

    def influences(p: Pos): Boolean =
      p.withinBounds(minPos, maxPos)

  object Task:

    def make(cmd: String, p0x: String, p0y: String, p1x: String, p1y: String): Task =
      Task(cmd, (x = p0x.toInt, y = p0y.toInt), (x = p1x.toInt, y = p1y.toInt))

    def fromLine(s: String): Task =
      s match
        case s"toggle $p0x,$p0y through $p1x,$p1y" => Task.make("toggle", p0x, p0y, p1x, p1y)
        case s"turn on $p0x,$p0y through $p1x,$p1y" => Task.make("on", p0x, p0y, p1x, p1y)
        case s"turn off $p0x,$p0y through $p1x,$p1y" => Task.make("off", p0x, p0y, p1x, p1y)


  abstract class Lights[A](tasks: Vector[Task]):
    val zero:   A
    val toggle: A => A
    val on:     A => A
    val off:    A => A

    def instruction(a: A, task: Task): A =
      task.inst match
        case "toggle" => toggle(a)
        case "on"     => on(a)
        case "off"    => off(a)

    def runLight(p: Pos): A =
      tasks.filter(_.influences(p)).foldLeft(zero)(instruction)

    def runAllLights: Vector[A] =
      Vector.tabulate(1000, 1000)((x, y) => runLight(x, y)).flatten

  class BooleanLights(val tasks: Vector[Task]) extends Lights[Boolean](tasks):
    val zero: Boolean              = false
    val toggle: Boolean => Boolean = v => !v
    val on: Boolean => Boolean     = _ => true
    val off: Boolean => Boolean    = _ => false

  val tasks: Vector[Task] = lines.map(Task.fromLine)

  override lazy val answer1: Int = BooleanLights(tasks).runAllLights.count(_ == true)

  /**
   * Part 2:
   *
   * You just finish implementing your winning light pattern when you realize
   * you mistranslated Santa's message from Ancient Nordic Elvish.
   *
   * The light grid you bought actually has individual brightness controls;
   * each light can have a brightness of zero or more. The lights all start at
   * zero.
   *
   * The phrase turn on actually means that you should increase the brightness
   * of those lights by 1.
   *
   * The phrase turn off actually means that you should decrease the brightness
   * of those lights by 1, to a minimum of zero.
   *
   * The phrase toggle actually means that you should increase the brightness of
   * those lights by 2.
   *
   * For example:
   *
   * - turn on 0,0 through 0,0 would increase the total brightness by 1.
   * - toggle 0,0 through 999,999 would increase the total brightness by 2000000.
   *
   * What is the total brightness of all lights combined after following Santa's
   * instructions?
   */

  class IntLights(val tasks: Vector[Task]) extends Lights[Int](tasks):
    val zero: Int          = 0
    val toggle: Int => Int = v => v + 2
    val on: Int => Int     = v => v + 1
    val off: Int => Int    = v => if v <= 0 then 0 else v - 1

  override lazy val answer2: Int = IntLights(tasks).runAllLights.sum
