package aoc2026

import org.scalatest.funsuite.AnyFunSuite

class Test2026 extends AnyFunSuite:

  test("Day 01: Dusty Shed"):
    assertResult(99912526)(Day01.answer1)
    assertResult(544753692)(Day01.answer2)
