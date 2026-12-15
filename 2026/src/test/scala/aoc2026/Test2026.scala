package aoc2026

import org.scalatest.funsuite.AnyFunSuite

class Test2026 extends AnyFunSuite:

  test("Day 01: Dusty Shed"):
    assertResult(99912526)(Day01.answer1)
    assertResult(544753692)(Day01.answer2)

  test("Day 02: Fulminating Farmland"):
    assertResult(3582)(Day02.answer1)
    assertResult(5695)(Day02.answer2)

  test("Day 03: Foggy Forest"):
    assertResult(288)(Day03.answer1)
    assertResult(1164)(Day03.answer2)

  test("Day 04: Perilous Pier"):
    assertResult(7897)(Day04.answer1)
    assertResult(1589)(Day04.answer2)

  test("Day 05: Rhythmic Factory"):
    assertResult(23972)(Day05.answer1)
    assertResult(41361389)(Day05.answer2)

  test("Day 06: Obscured Airfield"):
    assertResult(1315)(Day06.answer1)
    assertResult("33,51")(Day06.answer2)

  test("Day 07: Lava Flows"):
    import Day07.*
    assertResult("17803,19883")(solve1(instructions, "SHOVEL")) // Naive solver
    assertResult("17803,19883")(solve2(instructions, "SHOVEL")) // Z3 solver
    assertResult("17803,19883")(solve3(instructions, "SHOVEL")) // Gauss-Jordan solver

    assertResult("15163,11709")(solve2(instructions, "X")) // Z3 solver
    assertResult("15163,11709")(solve3(instructions, "X")) // Gauss-Jordan solver

  test("Day 08: Word Pass"):
    assertResult("tbqvkptbqjfqvftb")(Day08.answer1)
    assertResult("fkpttfvqjfkpqbqj")(Day08.answer2)

  test("Day 09: Peaceful Parlour"):
    assertResult(7984704548L)(Day09.answer1)
    assertResult(8771038389L)(Day09.answer2)

  test("Day 10: Icy Expanse"):
    assertResult(38725779456L)(Day10.answer1)
    assertResult(1069376000L)(Day10.answer2)

  test("Day 11: Sprawling Warehouse"):
    assertResult(1997740)(Day11.answer1)
    assertResult(217035305109676L)(Day11.answer2)

  test("Day 12: Unfathomable Workshop"):
    assertResult(990240950358056L)(Day12.answer1)
