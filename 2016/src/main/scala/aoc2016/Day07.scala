package aoc2016

import nmcb.*

import scala.Option.when
import scala.annotation.tailrec

object Day07 extends AoC:

  /**
   * Part 1:
   *
   * While snooping around the local network of EBHQ, you compile a list of IP
   * addresses (they're IPv7, of course; IPv6 is much too limited). You'd like
   * to figure out which IPs support TLS (transport-layer snooping).
   *
   * An IP supports TLS if it has an Autonomous Bridge Bypass Annotation, or
   * ABBA. An ABBA is any four-character sequence which consists of a pair of
   * two different characters followed by the reverse of that pair, such as
   * xyyx or abba. However, the IP also must not have an ABBA within any
   * hypernet sequences, which are contained by square brackets.
   *
   * For example:
   *
   * - abba[mnop]qrst supports TLS (abba outside square brackets).
   * - abcd[bddb]xyyx does not support TLS (bddb is within square brackets,
   *   even though xyyx is outside square brackets).
   * - aaaa[qwer]tyui does not support TLS (aaaa is invalid; the interior
   *   characters must be different).
   * - ioxxoj[asdfgh]zxcvbn supports TLS (oxxo is outside square brackets,
   *   even though it's within a larger string).
   *
   * How many IPs in your puzzle input support TLS?
   */

  case class IP(supernets: Vector[String], hypernets: Vector[String]):

    private def isAbba(s: String): Boolean =
      s.length == 4 && s(0) != s(1) && s == s.reverse

    def hasTLS: Boolean =
      supernets.exists(_.sliding(4).exists(isAbba)) && !hypernets.exists(_.sliding(4).exists(isAbba))

    private def isAba(s: String, containing: Option[(Char, Char)] = None): Option[(Char, Char)] =
      containing match
        case None =>
          when(s.length == 3 && s(0) != s(1) && s == s.reverse)((s(0), s(1)))
        case Some((outer, inner)) =>
          when(s.length == 3 && s(0) != s(1) && s == s.reverse && s(0) == outer && s(1) == inner)((s(0), s(1)))

    def hasSSL: Boolean =
      val abas = supernets.flatMap(_.sliding(3).flatMap(isAba(_)))
      val babs = abas.map(_.swap)
      babs.nonEmpty && hypernets.exists(net => babs.exists(bab => net.sliding(3).exists(chars => isAba(chars, Some(bab)).isDefined)))


  object IP:

    def fromString(s: String): IP =
      @tailrec
      def loop(todo: String, supernet: Boolean = true, supernets: Vector[String] = Vector.empty, hypernets: Vector[String] = Vector.empty): IP =
        val chars = if supernet then todo.takeWhile(_ != '[') else todo.takeWhile(_ != ']')
        val rest  = todo.drop(chars.length + 1)
        val nextSupernets = if  supernet then supernets :+ chars else supernets
        val nextHypernets = if !supernet then hypernets :+ chars else hypernets
        if rest.length > 1 then
          loop(rest, !supernet, nextSupernets, nextHypernets)
        else
          IP(nextSupernets, nextHypernets)
      loop(s)

  val ips: Vector[IP] = lines.map(IP.fromString)

  override lazy val answer1: Int = ips.count(_.hasTLS)

  /**
   * Part 2:
   *
   * You would also like to know which IPs support SSL (super-secret
   * listening).
   *
   * An IP supports SSL if it has an Area-Broadcast Accessor, or ABA,
   * anywhere in the supernet sequences (outside any square bracketed
   * sections), and a corresponding Byte Allocation Block, or BAB,
   * anywhere in the hypernet sequences. An ABA is any three-character
   * sequence which consists of the same character twice with a different
   * character between them, such as xyx or aba. A corresponding BAB is
   * the same characters but in reversed positions: yxy and bab,
   * respectively.
   *
   * For example:
   *
   * - aba[bab]xyz supports SSL (aba outside square brackets with
   *   corresponding bab within square brackets).
   * - xyx[xyx]xyx does not support SSL (xyx, but no corresponding
   *   yxy).
   * - aaa[kek]eke supports SSL (eke in supernet with corresponding
   *   kek in hypernet; the aaa sequence is not related, because the
   *   interior character must be different).
   * - zazbz[bzb]cdb supports SSL (zaz has no corresponding aza, but
   *   zbz has a corresponding bzb, even though zaz and zbz overlap).
   *
   * How many IPs in your puzzle input support SSL?
   */

  override lazy val answer2: Int = ips.count(_.hasSSL)
