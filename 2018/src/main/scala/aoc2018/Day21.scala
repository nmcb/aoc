package aoc2018

import nmcb.*

import scala.annotation.tailrec

object Day21 extends AoC:

  /**
   * Part 1:
   *
   * You should have been watching where you were going, because as you wander
   * the new North Pole base, you trip and fall into a very deep hole!
   *
   * Just kidding. You're falling through time again.
   *
   * If you keep up your current pace, you should have resolved all of the
   * temporal anomalies by the next time the device activates. Since you have
   * very little interest in browsing history in 500-year increments for the
   * rest of your life, you need to find a way to get back to your present
   * time.
   *
   * After a little research, you discover two important facts about the
   * behavior of the device:
   *
   * First, you discover that the device is hard-wired to always send you back
   * in time in 500-year increments. Changing this is probably not feasible.
   *
   * Second, you discover the activation system (your puzzle input) for the
   * time travel module. Currently, it appears to run forever without halting.
   *
   * If you can cause the activation system to halt at a specific moment, maybe
   * you can make the device send you so far back in time that you cause an
   * integer underflow in time itself and wrap around back to your current
   * time!
   *
   * The device executes the program as specified in manual section one and
   * manual section two.
   *
   * Your goal is to figure out how the program works and cause it to halt. You
   * can only control register 0; every other register begins at 0 as usual.
   *
   * Because time travel is a dangerous activity, the activation system begins
   * with a few instructions which verify that bitwise AND (via bani) does a
   * numeric operation and not an operation as if the inputs were interpreted
   * as strings. If the test fails, it enters an infinite loop re-running the
   * test instead of allowing the program to execute normally. If the test
   * passes, the program continues, and assumes that all other bitwise
   * operations (banr, bori, and borr) also interpret their inputs as numbers.
   * (Clearly, the Elves who wrote this system were worried that someone might
   * introduce a bug while trying to emulate this system with a scripting
   * language.)
   *
   * What is the lowest non-negative integer value for register 0 that causes
   * the program to halt after executing the fewest instructions? (Executing
   * the same instruction multiple times counts as multiple instructions
   * executed.)
   */

  /**
   * Credits - https://www.reddit.com/r/adventofcode/comments/a86jgt/comment/ec8fnq8
   *
   * Realizing that the only time register 0 was being used was on line 28, in:
   *
   * 28: eqrr 5 0 1
   *
   * Together with the rest of the program not containing an eqrr instruction
   * yields, that we can just check what register 5 contains the first time the
   * line is executed.
   */

  import Day16.*
  import Day19.*
  import Day19.Inst
  import Inst.*

  extension (cpu: CPU)

    @tailrec
    def nextAfterEQRR: CPU =
      if      cpu.halted                             then cpu
      else if cpu.program(cpu.pc).isInstanceOf[EQRR] then cpu.execute(cpu.program(cpu.pc))
                                                     else cpu.execute(cpu.program(cpu.pc)).nextAfterEQRR

  val cpu: CPU = CPU.load(lines)
  
  override lazy val answer1: Int = cpu.nextAfterEQRR.mem.valueOf(5)

  /**
   * Part 2:
   *
   * In order to determine the timing window for your underflow exploit, you
   * also need an upper bound:
   *
   * What is the lowest non-negative integer value for register 0 that causes
   * the program to halt after executing the most instructions? (The program
   * must actually halt; running forever does not count as halting.)
   */

  /**
   * For part 2, we check when the value in register 5 repeats. When it does,
   * the last value must have been the one that causes the most instructions.
   * The solution takes about 2 minutes so the result is copied in.
   */
  // override lazy val answer2: Int = Cycle.find(cpu, _.nextAfterEQRR, _.mem.valueOf(5)).cycleLast.mem.valueOf(5)
  override lazy val answer2: Int = 5876609
