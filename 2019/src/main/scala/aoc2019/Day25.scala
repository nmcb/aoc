package aoc2019

import nmcb.*

import scala.util.matching.{Regex, UnanchoredRegex}

/** @see Credits - https://github.com/sim642 */
object Day25 extends AoC:

  /**
   * Part 1:
   *
   * As you approach Santa's ship, your sensors report two important details:
   *
   * First, that you might be too late: the internal temperature is -40
   * degrees.
   *
   * Second, that one faint life signature is somewhere on the ship.
   *
   * The airlock door is locked with a code; your best option is to send in a
   * small droid to investigate the situation. You attach your ship to Santa's,
   * break a small hole in the hull, and let the droid run in before you seal
   * it up again. Before your ship starts freezing, you detach your ship and
   * set it to automatically stay within range of Santa's ship.
   *
   * This droid can follow basic instructions and report on its surroundings;
   * you can communicate with it through an Intcode program (your puzzle input)
   * running on an ASCII-capable computer.
   *
   * As the droid moves through its environment, it will describe what it
   * encounters. When it says Command?, you can give it a single instruction
   * terminated with a newline (ASCII code 10). Possible instructions are:
   *
   * - Movement via north, south, east, or west.
   * - To take an item the droid sees in the environment, use the command take
   *   <name of item>. For example, if the droid reports seeing a red ball,
   *   you can pick it up with take red ball.
   * - To drop an item the droid is carrying, use the command drop <name of
   *   item>. For example, if the droid is carrying a green ball, you can drop
   *   it with drop green ball.
   * - To get a list of all of the items the droid is currently carrying, use
   *   the command inv (for "inventory").
   *
   * Extra spaces or other characters aren't allowed - instructions must be
   * provided precisely.
   *
   * Santa's ship is a Reindeer-class starship; these ships use
   * pressure-sensitive floors to determine the identity of droids and crew
   * members. The standard configuration for these starships is for all droids
   * to weigh exactly the same amount to make them easier to detect. If you
   * need to get past such a sensor, you might be able to reach the correct
   * weight by carrying items from the environment.
   *
   * Look around the ship and see if you can find the password for the main
   * airlock.
   */

  import cpu.*

  def runInteractive(program: Mem): Unit =

    val reader: java.io.BufferedReader =
      Console.in

    val inputs: LazyList[Value] =
      LazyList.unfold(()): _ =>
        val c = reader.read()
        if c < 0 then None else Some((c.toLong, ()))

    val outputs = CPU(program, stdin = inputs).outputs
    outputs.foreach(c => print(c.toChar))

  val Room: UnanchoredRegex =
    """== (.+) ==
      |.*
      |
      |Doors here lead:
      |((?:- \w+
      |)+)(?:
      |Items here:
      |((?:- [\w ]+
      |)+))?
      |(?:Command\?|(?:.|\n)*?(\d+))""".stripMargin.r.unanchored

  val ListItem: Regex       = """- ([\w ]+)""".r
  val Take: UnanchoredRegex = """You take the ([\w ]+)\.""".r.unanchored
  val Drop: UnanchoredRegex = """You drop the ([\w ]+)\.""".r.unanchored

  case class Droid(room: String, doors: Set[String], items: Set[String], inventory: Set[String], password: Option[Int])(val cpu: CPU):

    def run(command: String): Droid =
      val inputs    = (command + "\n").map(_.toLong).to(LazyList)
      val outputs   = cpu.copy(stdin = inputs).outputStates
      val stdout    = outputs.map((_,value) => value.toChar).mkString
      val (next, _) = outputs.last

      stdout match
        case Room(room, doors, items, pwd) =>
          val nextDoors = ListItem.findAllMatchIn(doors).map(_.group(1)).toSet
          val nextItems = if items == null then Set.empty[String] else ListItem.findAllMatchIn(items).map(_.group(1)).toSet
          Droid(room, nextDoors, nextItems, inventory, password.orElse(Option(pwd).map(_.toInt)))(next)
        case Take(item) =>
          Droid(room, doors, items - item, inventory + item, password)(next)
        case Drop(item) =>
          Droid(room, doors, items + item, inventory - item, password)(next)

    def move(door: String): Droid =
      require(doors.contains(door))
      run(door)

    infix def take(item: String): Droid =
      require(items.contains(item))
      run(s"take $item")

    infix def drop(item: String): Droid =
      require(inventory.contains(item))
      run(s"drop $item")

  object Droid:

    def apply(cpu: CPU): Droid =
      val outputs   = cpu.outputStates
      val stdout    = outputs.map((_,value) => value.toChar).mkString
      val (next, _) = outputs.last

      stdout match
        case Room(room, doors, items, password2) =>
          val doorsSet = ListItem.findAllMatchIn(doors).map(_.group(1)).toSet
          val itemsSet = if items == null then Set.empty[String] else ListItem.findAllMatchIn(items).map(_.group(1)).toSet
          Droid(room, doorsSet, itemsSet, Set.empty, Option(password2).map(_.toInt))(next)

  val badItems: Set[String] =
    Set(
      "escape pod",
      "infinite loop",
      "giant electromagnet",
      "photons",
      "molten lava",
    )

  val opposite: Map[String, String] =
    Map(
      "north" -> "south",
      "south" -> "north",
      "east"  -> "west",
      "west"  -> "east",
    )

  val securityRoom: String =
    "Security Checkpoint"

  def collectItems(droid: Droid, excludeDoor: Option[String] = None): Droid =
    val collected = droid.items.filterNot(badItems).foldLeft(droid)(_ take _)
    if droid.room == securityRoom then
      collected
    else
      collected
        .doors
        .filterNot(excludeDoor.contains)
        .foldLeft(collected): (collect, door) =>
          val back = opposite(door)
          collectItems(collect.move(door), Some(back)).move(back)

  def goToSecurityRoom(droid: Droid): Droid =

    def bfs(start: Droid): Option[Droid] =
      val todo  = collection.mutable.Queue(start)
      var found = Option.empty[Droid]

      while todo.nonEmpty && found.isEmpty do
        val current = todo.dequeue()
        current
          .doors
          .iterator
          .map(current.move)
          .foreach: next =>
            if next.room == securityRoom then
              found = Some(next)
            else
              todo.enqueue(next)

      found

    bfs(droid).get


  def findPressureSensitiveFloorDoor(droidState: Droid): String =
    droidState.doors.find(droidState.move(_).room == securityRoom).get

  def findPassword(program: Mem): Int =

    val initial  = Droid(CPU(program))
    val items    = collectItems(initial)
    val security = goToSecurityRoom(items)
    val pressure = findPressureSensitiveFloorDoor(security)

    val password =
      security
        .inventory
        .subsets()
        .map: dropped =>
          dropped.foldLeft(security)(_ drop _).move(pressure)
        .flatMap(_.password)
        .next()

    password


  val program: Mem = Mem.load(input)

  override lazy val answer1: Int = findPassword(program)

  /**
   * Part 2:
   *
   * As you move through the main airlock, the air inside the ship is already
   * heating up to reasonable levels. Santa explains that he didn't notice you
   * coming because he was just taking a quick nap. The ship wasn't frozen; he
   * just had the thermostat set to "North Pole".
   *
   * You make your way over to the navigation console. It beeps. "Status:
   * Stranded. Please supply measurements from 49 stars to recalibrate."
   *
   * "49 stars? But the Elves told me you needed fifty--"
   *
   * Santa just smiles and nods his head toward the window. There, in the
   * distance, you can see the center of the Solar System: the Sun!
   *
   * The navigation console beeps again.
   *
   * You get the 50th star for free. Enjoy!
   */
