package aoc2019

import nmcb.*
import nmcb.predef.*

import scala.annotation.tailrec

object Day13 extends AoC:

  /**
   * Part 1:
   *
   * As you ponder the solitude of space and the ever-increasing three-hour
   * roundtrip for messages between you and Earth, you notice that the Space
   * Mail Indicator Light is blinking. To help keep you sane, the Elves have
   * sent you a care package.
   *
   * It's a new game for the ship's arcade cabinet! Unfortunately, the arcade
   * is all the way on the other end of the ship. Surely, it won't be hard to
   * build your own - the care package even comes with schematics.
   *
   * The arcade cabinet runs Intcode software like the game the Elves sent
   * (your puzzle input). It has a primitive screen capable of drawing square
   * tiles on a grid. The software draws tiles to the screen with output
   * instructions: every three output instructions specify the x position
   * (distance from the left), y position (distance from the top), and tile id.
   * The tile id is interpreted as follows:
   *
   * - 0 is an empty tile. No game object appears in this tile.
   * - 1 is a wall tile. Walls are indestructible barriers.
   * - 2 is a block tile. Blocks can be broken by the ball.
   * - 3 is a horizontal paddle tile. The paddle is indestructible.
   * - 4 is a ball tile. The ball moves diagonally and bounces off objects.
   *
   * For example, a sequence of output values like 1,2,3,6,5,4 would draw a
   * horizontal paddle tile (1 tile from the left and 2 tiles from the top)
   * and a ball tile (6 tiles from the left and 5 tiles from the top).
   *
   * Start the game.
   *
   * How many block tiles are on the screen when the game exits?
   */

  import cpu.*

  enum Tile(val id: Long) derives CanEqual:
    case Empty  extends Tile(0)
    case Wall   extends Tile(1)
    case Block  extends Tile(2)
    case Paddle extends Tile(3)
    case Ball   extends Tile(4)

  object Tile:
    def fromId(id: Long): Tile =
      Tile.values.findFirst(_.id == id)

  import Tile.*

  type Pos = (x: Long, y: Long)

  extension (outputs: LazyList[Value])
    
    def render: Map[Pos, Tile] =
      outputs.grouped(3).foldLeft(Map.empty[Pos, Tile]):
        case (result, LazyList(x, y, id)) => result.updated((x, y), Tile.fromId(id))
        case output                       => sys.error(s"invalid output: $output")

  val program: Mem = Mem.load(input)

  type Pixel = (Pos, Tile)

  extension (pixel: Pixel)
    def pos: Pos   = pixel._1
    def tile: Tile = pixel._2

  case class GameState(paddle: Option[Pos], ball: Option[Pos], score: Option[Value], display: Map[Pos,Tile]):

    def updated(loc: Pos, value: Value): GameState =
      (loc,value) match
        case ((-1, 0), score) => copy(score   = Some(score))
        case (loc, 3)         => copy(paddle  = Some(loc), display = display.updated(loc, Paddle))
        case (loc, 4)         => copy(ball    = Some(loc), display = display.updated(loc, Ball))
        case (loc, tile)      => copy(display = display.updated(loc, Tile.fromId(tile)))

  override lazy val answer1: Int   = CPU(program).outputs.render.values.count(_ == Block)

  /**
   * Part 2:
   *
   * The game didn't run because you didn't put in any quarters. Unfortunately,
   * you did not bring any quarters. Memory address 0 represents the number of
   * quarters that have been inserted; set it to 2 to play for free.
   *
   * The arcade cabinet has a joystick that can move left and right. The
   * software reads the position of the joystick with input instructions:
   *
   * - If the joystick is in the neutral position, provide 0.
   * - If the joystick is tilted to the left, provide -1.
   * - If the joystick is tilted to the right, provide 1.
   *
   * The arcade cabinet also has a segment display capable of showing a single
   * number that represents the player's current score. When three output
   * instructions specify X=-1, Y=0, the third output instruction is not a
   * tile; the value instead specifies the new score to show in the segment
   * is play. For example, a sequence of output values like -1,0,12345 would
   * show 12345 as the player's current score.
   *
   * Beat the game by breaking all the blocks. What is your score after the last
   * block is broken?
   */

  extension (state: GameState)

    def echo(): Unit =

      val Home   = "\u001b[H"
      val Clear  = "\u001b[2J"
      val Bold   = "\u001b[1m"
      val Reset  = "\u001b[0m"
      val Green  = "\u001b[32m"
      val Yellow = "\u001b[33m"
      val Red    = "\u001b[31m"
      val Blue   = "\u001b[34m"
      val White  = "\u001b[97m"

      val sprites =
        Map(
          Empty  -> (" "),
          Wall   -> (Green + "█"),
          Block  -> (Blue + "░"),
          Paddle -> (White + Bold + "‒" + Reset),
          Ball   -> (Red + Bold + "O" + Reset),
        )

      val buffer = collection.mutable.ListBuffer(Home + Clear)
      buffer += s"$White$Bold  Score: ${state.score.getOrElse(666)}  Blocks: ${state.display.values.count(_ == Block)} $Reset\n"

      val maxX = state.display.maxBy(_.pos.x).pos.x.toInt
      val maxY = state.display.maxBy(_.pos.y).pos.y.toInt

      for y <- 0 to maxY do
        for x <- 0 to maxX do
          buffer += sprites(state.display((x, y)))
        buffer += "\n"
      buffer += Reset

      println(buffer.mkString)
      Thread.sleep(25)

  def play(program: Mem, onScreen: Boolean): Value =
    @tailrec
    def loop(cpu: CPU, game: GameState): Value =
      val executions = cpu.executeAll
      if executions.isEmpty then
        game.score.get
      else
        val outputs = executions.flatMap(_.outputOption)
        val frame = outputs.grouped(3).foldLeft(game):
          case (result, LazyList(x, y, value)) => result.updated((x, y), value)
          case (_, _) => sys.error("incomplete output")

        val ballX   = frame.ball.get.x
        val paddleX = frame.paddle.get.x
        val input   = ballX.compareTo(paddleX).sign
        val next    = executions.last.cpu.copy(stdin = LazyList(input))

        if onScreen then frame.echo()
        loop(next, frame)
    loop(CPU(program + (0 -> 2L)), GameState(None, None, None, Map.empty.withDefaultValue(Empty)))

  override lazy val answer2: Value = play(program, onScreen = false)
