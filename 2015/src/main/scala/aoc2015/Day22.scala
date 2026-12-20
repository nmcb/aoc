package aoc2015

import nmcb.*

import scala.annotation.tailrec

object Day22 extends AoC:

  /**
   * Part 1:
   *
   * Little Henry Case decides that defeating bosses with swords and stuff is
   * boring. Now he's playing the game with a wizard. Of course, he gets stuck
   * on another boss and needs your help again.
   *
   * In this version, combat still proceeds with the player and the boss taking
   * alternating turns. The player still goes first. Now, however, you don't
   * get any equipment; instead, you must choose one of your spells to cast.
   * The first character at or below 0 hit points loses.
   *
   * Since you're a wizard, you don't get to wear armour, and you can't attack
   * normally. However, since you do magic damage, your opponent's armour is
   * ignored, and so the boss effectively has zero armour as well. As before,
   * if armour (from a spell, in this case) would reduce damage below 1, it
   * becomes 1 instead - that is, the boss' attacks always deal at least 1
   * damage.
   *
   * On each of your turns, you must select one of your spells to cast. If
   * you cannot afford to cast any spell, you lose. Spells cost mana; you
   * start with 500 mana, but have no maximum limit. You must have enough mana
   * to cast a spell, and its cost is immediately deducted when you cast it.
   * Your spells are Magic Missile, Drain, Shield, Poison, and Recharge.
   *
   * - Magic Missile costs 53 mana. It instantly does 4 damage.
   * - Drain costs 73 mana. It instantly does 2 damage and heals you for 2 hit
   *   points.
   * - Shield costs 113 mana. It starts an effect that lasts for 6 turns. While
   *   it is active, your armour is increased by 7.
   * - Poison costs 173 mana. It starts an effect that lasts for 6 turns. At
   *   the start of each turn while it is active, it deals the boss 3 damage.
   * - Recharge costs 229 mana. It starts an effect that lasts for 5 turns. At
   *   the start of each turn while it is active, it gives you 101 new mana.
   *
   * Effects all work the same way. Effects apply at the start of both the
   * player's turns and the boss' turns. Effects are created with a timer (the
   * number of turns they last); at the start of each turn, after they apply any
   * effect they have, their timer is decreased by one. If this decreases the
   * timer to zero, the effect ends. You cannot cast a spell that would start an
   * effect which is already active. However, effects can be started on the same
   * turn they end.
   *
   * For example, suppose the player has 10 hit points and 250 mana, and that the
   * boss has 13 hit points and 8 damage:
   *
   * -- Player turn --
   * - Player has 10 hit points, 0 armour, 250 mana
   * - Boss has 13 hit points
   *   Player casts Poison.
   *
   * -- Boss turn --
   * - Player has 10 hit points, 0 armour, 77 mana
   * - Boss has 13 hit points
   *   Poison deals 3 damage; its timer is now 5.
   *   Boss attacks for 8 damage.
   *
   * -- Player turn --
   * - Player has 2 hit points, 0 armour, 77 mana
   * - Boss has 10 hit points
   *   Poison deals 3 damage; its timer is now 4.
   *   Player casts Magic Missile, dealing 4 damage.
   *
   * -- Boss turn --
   * - Player has 2 hit points, 0 armour, 24 mana
   * - Boss has 3 hit points
   *   Poison deals 3 damage. This kills the boss, and the player wins.
   *   Now, suppose the same initial conditions, except that the boss has 14 hit points instead:
   *
   * -- Player turn --
   * - Player has 10 hit points, 0 armour, 250 mana
   * - Boss has 14 hit points
   *   Player casts Recharge.
   *
   * -- Boss turn --
   * - Player has 10 hit points, 0 armour, 21 mana
   * - Boss has 14 hit points
   *   Recharge provides 101 mana; its timer is now 4.
   *   Boss attacks for 8 damage!
   *
   * -- Player turn --
   * - Player has 2 hit points, 0 armour, 122 mana
   * - Boss has 14 hit points
   *   Recharge provides 101 mana; its timer is now 3.
   *   Player casts Shield, increasing armour by 7.
   *
   * -- Boss turn --
   * - Player has 2 hit points, 7 armour, 110 mana
   * - Boss has 14 hit points
   *   Shield's timer is now 5.
   *   Recharge provides 101 mana; its timer is now 2.
   *   Boss attacks for 8 - 7 = 1 damage!
   *
   * -- Player turn --
   * - Player has 1 hit point, 7 armour, 211 mana
   * - Boss has 14 hit points
   *   Shield's timer is now 4.
   *   Recharge provides 101 mana; its timer is now 1.
   *   Player casts Drain, dealing 2 damage, and healing 2 hit points.
   *
   * -- Boss turn --
   * - Player has 3 hit points, 7 armour, 239 mana
   * - Boss has 12 hit points
   *   Shield's timer is now 3.
   *   Recharge provides 101 mana; its timer is now 0.
   *   Recharge wears off.
   *   Boss attacks for 8 - 7 = 1 damage!
   *
   * -- Player turn --
   * - Player has 2 hit points, 7 armour, 340 mana
   * - Boss has 12 hit points
   *   Shield's timer is now 2.
   *   Player casts Poison.
   *
   * -- Boss turn --
   * - Player has 2 hit points, 7 armour, 167 mana
   * - Boss has 12 hit points
   *   Shield's timer is now 1.
   *   Poison deals 3 damage; its timer is now 5.
   *   Boss attacks for 8 - 7 = 1 damage!
   *
   * -- Player turn --
   * - Player has 1 hit point, 7 armour, 167 mana
   * - Boss has 9 hit points
   *   Shield's timer is now 0.
   *   Shield wears off, decreasing armour by 7.
   *   Poison deals 3 damage; its timer is now 4.
   *   Player casts Magic Missile, dealing 4 damage.
   *
   * -- Boss turn --
   * - Player has 1 hit point, 0 armour, 114 mana
   * - Boss has 2 hit points
   *   Poison deals 3 damage. This kills the boss, and the player wins.
   *
   *   You start with 50 hit points and 500 mana points. The boss's actual
   *   stats are in your puzzle input. What is the least amount of mana you
   *   can spend and still win the fight? (Do not include mana recharge effects
   *   as "spending" negative mana.)
   */

  enum Spell(val cost: Int, val duration: Int) derives CanEqual:
    case MagicMissile extends Spell(53, 1)
    case Drain        extends Spell(73, 1)
    case Shield       extends Spell(113, 6)
    case Poison       extends Spell(173, 6)
    case Recharge     extends Spell(229, 5)

  import Spell.*
  
  val Spells: Set[Spell] = Set(MagicMissile, Drain, Shield, Poison, Recharge)

  case class Game(
     player: Int,
     mana:   Int,
     spent:  Int,
     armour: Int,
     boss:   Int,
     damage: Int,
     spells: Map[Spell, Int] = Map.empty
  ):

    extension (active: (Spell, Int))
      def spell: Spell  = active._1
      def duration: Int = active._2

    def nextGame: Game =
      spells.foldLeft(copy(armour = 0))(_ runsSpells _)

    infix def runsSpells(active: (Spell, Int)): Game =
      val next = effect(active.spell)
      if active.duration == 1 then
        next.copy(spells = spells.removed(active.spell))
      else
        next.copy(spells = spells.updated(active.spell, active.duration - 1))

    def effect(spell: Spell): Game =
      spell match
        case MagicMissile => copy(boss = boss - 4)
        case Drain        => copy(player = player + 2, boss = boss - 2)
        case Shield       => copy(armour = 7)
        case Poison       => copy(boss = boss - 3)
        case Recharge     => copy(mana = mana + 101)

    def playerTurn(spell: Spell): Game =
      copy(
        mana    = mana - spell.cost,
        spent   = spent + spell.cost,
        spells  = spells + (spell -> spell.duration)
      )

    def bossTurn: Game =
      copy(player = player - (damage - armour).max(1))

    def hardMode: Game =
      copy(player = player - 1)

    def play(hard: Boolean): Int =

      case class GameState(game: Game, playersTurn: Boolean)

      @tailrec
      def loop(result: Int, stack: List[GameState]): Int =
        stack match
          case Nil =>
            result
          case GameState(game, playersTurn) :: rest =>

            val before = if hard && playersTurn then game.hardMode else game
            val after  = before.nextGame

            if before.spent >= result || before.player <= 0 then
              loop(result, rest)
            else if after.boss <= 0 then
              loop(result min after.spent, rest)
            else if !playersTurn then
              loop(result, GameState(after.bossTurn, !playersTurn) :: rest)
            else
              val gamePaths = Spells
                .diff(after.spells.keySet)
                .filter(_.cost <= after.mana)
                .map(spell => GameState(after.playerTurn(spell), !playersTurn))
                .toList
              loop(result, gamePaths ::: rest)


      loop(Int.MaxValue, List(GameState(this, true)))

  val game: Game =
    Game(
      player = 50,
      mana   = 500,
      spent  = 0,
      armour = 0,
      boss   = 71,
      damage = 10
    )

  override lazy val answer1: Int = game.play(hard = false)

  /**
   * Part 2:
   *
   * On the next run through the game, you increase the difficulty to hard.
   *
   * At the start of each player turn (before any other effects apply), you
   * lose 1 hit point. If this brings you to or below 0 hit points, you lose.
   *
   * With the same starting stats for you and the boss, what is the least
   * amount of mana you can spend and still win the fight?
   */

  override lazy val answer2: Int = game.play(hard = true)
