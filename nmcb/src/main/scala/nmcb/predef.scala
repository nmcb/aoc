package nmcb

import scala.annotation.tailrec

object predef:

  val HEX_ARRAY: Array[Char] =
    "0123456789abcdef".toCharArray


  extension [A](i: Iterator[A])

    def nth(n: Int): A =
      i.drop(n).next()

    def findFirst(f: A => Boolean): A =
      i.dropWhile(a => !f(a)).next()

    def findFirstNot(f: A => Boolean): A =
      i.dropWhile(a => f(a)).next()

    def findMap[B](f: A => Option[B]): B =
      i.flatMap(f).next()

    def drain: A =
      var a: A = i.next()
      while i.hasNext do a = i.next()
      a


  extension [A](i: Iterable[A])
    
    def slidingPairs: Iterable[(A, A)] =
      if i.isEmpty then Iterable.empty else i.zip(i.tail)

    def allPairs(using Ordering[(A, A)]): Iterator[(A, A)] =
      i.tails
        .drop(1)
        .flatMap(i.zip)
        .toVector
        .sorted
        .iterator

    def possibleSeq(maxLength: Int): LazyList[Vector[A]] =
      if maxLength <= 0 then
        LazyList(Vector.empty)
      else
        for
          init <- i.possibleSeq(maxLength - 1)
          a    <- i
        yield
          init :+ a

    def findFirst(f: A => Boolean): A =
      i.find(a => f(a)).getOrElse(sys.error("not found"))

    def findFirstNot(f: A => Boolean): A =
      findFirst(a => !f(a))

    def findMap[B](f: A => Option[B]): B =
      i.iterator.flatMap(f).next()

    def countElements[N](using numeric: Numeric[N]): Map[A, N] =
      i.groupMapReduce(identity)(_ => numeric.one)(numeric.plus)

    def elementCount[N](using numeric: Numeric[N]): Vector[(A, N)] =
      countElements.toVector

    def combinations2: Iterator[(A, A)] =
      i.toVector.combinations(2).map(c => (c.head, c.last))

  
  extension (s: String)
    def leftPadTo(length: Int, char: Char): String =
      List.fill(length - s.length)(char).mkString + s


  extension [K, V](memo: Memo[K, V])

    def memoize(k: K)(v: => V): V =
      memo.cache.getOrElseUpdate(k, v)


  case class Memo[K, V](cache: collection.mutable.Map[K, V])

  object Memo:

    import scala.collection.*

    def empty[K, V]: Memo[K, V] =
      Memo(mutable.Map.empty[K, V])

    def init[K,V](initial: (K, V)*): Memo[K, V] =
      Memo(mutable.Map.empty[K, V] ++ initial)


  extension [A, B](p: (A, B))
    def left: A  = p._1
    def right: B = p._2
    inline def fold[C](f: (A, B) => C): C                  = f(p.left, p.right)
    inline def leftMap[C](fa: A => C): (C, B)              = (fa(p.left), p.right)
    inline def rightMap[C](fb: B => C): (A, C)             = (p.left, fb(p.right))
    inline def bimap[C, D](fa: A => C, fb: B => D): (C, D) = (fa(p.left), fb(p.right))


  extension [A](t: (A, Int))
    def element: A = t._1
    def index: Int = t._2
    def count: Int = t._2


  extension (bytes: Array[Byte])
    def toHexString: String =
      val hexChars: Array[Char] = new Array[Char](bytes.length * 2)
      for j <- bytes.indices do
        val v = bytes(j) & 0xFF
        hexChars(j * 2) = HEX_ARRAY(v >>> 4)
        hexChars(j * 2 + 1) = HEX_ARRAY(v & 0x0F)
      String(hexChars)


  extension (a: Int)

    @tailrec
    infix def gcd(b: Int): Int =
      if b == 0 then a else b gcd(a % b)


  extension (a: Long)
  
    @tailrec
    infix def gcd(b: Long): Long =
      if a % b == 0 then b else b gcd (a % b)
  
    infix def lcm(b: Long): Long =
      a * b / (a gcd b)

  
  extension [A](graph: Map[A, Set[A]])
  
    def toMatrix(using CanEqual[A, A]): Vector[Vector[A]] =
  
      def nextRow(current: Vector[A], visited: Set[A]): Vector[A] =
        @tailrec
        def loop(index: Int = 0, visited: Set[A] = visited, result: Vector[A] = Vector.empty): Vector[A] =
          if index == current.size then
            result
          else
            val from = current(index)
            val next = graph(from).diff(visited).head
            loop(index + 1, visited + next, result :+ next)
        loop()
  
      @tailrec
      def loop(todo: Set[A], result: Vector[Vector[A]], visited: Set[A]): Vector[Vector[A]] =
        if todo.isEmpty then
          result
        else
          val next = nextRow(result.last, visited)
          loop(todo -- next, result :+ next, visited ++ next)

      val Seq(c1, c2, c3, c4) = graph.filter((_, ns) => ns.size == 2).keys.toSeq
      val nw: A = c1
      val se: A = Seq(c2, c3, c4).maxBy(id => Dijkstra.runWithUnitDistances(nw, graph).pathTo(id).size)
      val Seq(ne: A, _: A) = Seq(c2, c3, c4).filterNot(_ == se)

      val row = Dijkstra.runWithUnitDistances(nw, graph).pathTo(ne).foldLeft(Vector(nw))(_ :+ _.to)
      loop(graph.keys.toSet -- row, Vector(row), row.toSet)
