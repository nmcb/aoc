package aoc2019

import nmcb.*

object Day08 extends AoC:

  /**
   * Part 1:
   *
   * The Elves' spirits are lifted when they realize you have an opportunity
   * to reboot one of their Mars rovers, and so they are curious if you would
   * spend a brief sojourn on Mars. You land your ship near the rover.
   *
   * When you reach the rover, you discover that it's already in the process
   * of rebooting! It's just waiting for someone to enter a BIOS password. The
   * Elf responsible for the rover takes a picture of the password (your puzzle
   * input) and sends it to you via the Digital Sending Network.
   *
   * Unfortunately, images sent via the Digital Sending Network aren't encoded
   * with any normal encoding; instead, they're encoded in a special Space
   * Image Format. None of the Elves seem to remember why this is the case.
   * They send you the instructions to decode it.
   *
   * Images are sent as a series of digits that each represent the color of a
   * single pixel. The digits fill each row of the image left-to-right, then
   * move downward to the next row, filling rows top-to-bottom until every
   * pixel of the image is filled.
   *
   * Each image actually consists of a series of identically-sized layers that
   * are filled in this way. So, the first digit corresponds to the top-left
   * pixel of the first layer, the second digit corresponds to the pixel to the
   * right of that on the same layer, and so on until the last digit, which
   * corresponds to the bottom-right pixel of the last layer.
   *
   * For example, given an image 3 pixels wide and 2 pixels tall, the image
   * data 123456789012 corresponds to the following image layers:
   *
   * Layer 1: 123
   * 456
   *
   * Layer 2: 789
   * 012
   *
   * The image you received is 25 pixels wide and 6 pixels tall.
   *
   * To make sure the image wasn't corrupted during transmission, the Elves
   * would like you to find the layer that contains the fewest 0 digits. On
   * that layer, what is the number of 1 digits multiplied by the number of
   * 2 digits?
   */

  val sizeY = 6
  val sizeX = 25

  type Dig     = Int
  type Line[A] = List[A]

  case class Layer[A](digs: List[Line[A]]) derives CanEqual:

    given CanEqual[A, Dig] = CanEqual.derived

    def count(d: Dig): Int =
      digs.foldLeft(0)((a, l) => a + l.count(_ == d))

    def count0: Int =
      count(0)

    def count1: Int =
      count(1)

    def count2: Int =
      count(2)

    def map[B](f: A => B): Layer[B] =
      Layer(digs.map(_.map(f)))

    def zip[B](that: Layer[B]): Layer[(A, B)] =
      Layer(digs.zip(that.digs).map((da, db) => da.zip(db)))

  object Layer:

    def fill[A](a: A): Layer[A] =
      Layer((0 to sizeY).toList.map(_ => (0 to sizeX).toList.map(_ => a)))

  type Image[A] = List[Layer[A]]

  enum Pix derives CanEqual:
    case Black
    case Trans
    case White

    def render: Char =
      this match
        case Black => '░'
        case White => '█'
        case Trans => ' '

    def stack(that: Pix): Pix =
      (this, that) match
        case (_, Black) => Black
        case (_, White) => White
        case (_, Trans) => this

  import Pix.*
  
  extension (dig: Dig)

    def digitToPix: Pix =
      dig.runtimeChecked match
        case 0 => Black
        case 1 => White
        case 2 => Trans

  def solve1(image: Image[Dig]): Int =
    image
      .sortWith(_.count0 < _.count0)
      .headOption
      .map(l => l.count1 * l.count2)
      .get

  val image: Image[Dig] =
    input
      .toList
      .map(_.toString.toInt)
      .grouped(sizeX).toList
      .grouped(sizeY).toList
      .map(Layer.apply)

  override lazy val answer1: Int = solve1(image)

  /**
   * Part 2:
   *
   * Now you're ready to decode the image. The image is rendered by stacking
   * the layers and aligning the pixels with the same positions in each layer.
   * The digits indicate the color of the corresponding pixel: 0 is black, 1
   * is white, and 2 is transparent.
   *
   * The layers are rendered with the first layer in front and the last layer
   * in back. So, if a given position has a transparent pixel in the first and
   * second layers, a black pixel in the third layer, and a white pixel in the
   * fourth layer, the final image would have a black pixel at that position.
   *
   * For example, given an image 2 pixels wide and 2 pixels tall, the image
   * data 0222112222120000 corresponds to the following image layers:
   *
   * Layer 1: 02
   * 22
   *
   * Layer 2: 11
   * 22
   *
   * Layer 3: 22
   * 12
   *
   * Layer 4: 00
   * 00
   *
   * Then, the full image can be found by determining the top visible pixel in
   * each position:
   *
   * - The top-left pixel is black because the top layer is 0.
   * - The top-right pixel is white because the top layer is 2 (transparent),
   *   but the second layer is 1.
   * - The bottom-left pixel is white because the top two layers are 2, but
   *   the third layer is 1.
   * - The bottom-right pixel is black because the only visible pixel in that
   *   position is 0 (from layer 4).
   *
   * So, the final image looks like this:
   *
   * 01
   * 10
   *
   * What message is produced after decoding your image?
   */

  def solve2(image: Image[Dig]): String =

    def stack(top: Layer[Pix], bot: Layer[Pix]): Layer[Pix] =
      top.zip(bot).map((t, b) => b.stack(t))

    def render(layer: Layer[Pix]): String =
      layer.digs.map(line => line.map(_.render).mkString + "\n").mkString

    val layer = image.map(l => l.map(_.digitToPix)).foldRight(Layer.fill(Trans))(stack)
    render(layer)

  override lazy val answer2: String = "\n" + solve2(image)
