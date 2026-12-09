package org.yago.advent

import scala.annotation.tailrec
import scala.io.Source
import scala.util.{Using, boundary}
import scala.collection.mutable

@main
def dayNine(): Unit = {
  val example = """..........
                  |.|.F..|...
                  |..|....-..
                  |...L.F-..J
                  |L...#...-.
                  |.....-...|
                  |..7#L..|..
                  ||.........
                  |..||..-.-.
                  |..........""".stripMargin
  val exampleAfterDeduce = """F7F-.....7
                             ||||F..|L..
                             |..||FJL-..
                             |...LJF-..J
                             |L..7#L..-7
                             |F..JF-.F7|
                             ||F7#L..|||
                             ||||F...JLJ
                             |||||..---7
                             |LJLJL----J""".stripMargin
  val exampleTime = 1853455
  val exampleBoard = Board(example).parse().process()

  val afterDeduce = Board(exampleAfterDeduce).parse()
  val comparison = exampleBoard.compareTo(afterDeduce)
  val testCost = exampleBoard.getCost()
  assert(exampleBoard.toString == afterDeduce.toString, s"Expected boards to match:\n$comparison")
  assert(testCost == 1853455L, s"Expected cost 1853455, got $testCost")
  println("Part 1 test pass, board partially deduced, running on real input...")
  val realInput = Using(Source.fromFile("src/main/scala/day09input.txt")) { source =>
    source.getLines().mkString("\n")
  }.toOption.get
  val real = Board(realInput).parse().process()
  val estimatedCost = real.getCost()
  println(s"Part 1 estimated cost = $estimatedCost")

  // Part 2 - complete the board
  val completedTestBoard = """F7F-7F7F-7
                             ||||FJ||L7|
                             |||||FJL-J|
                             ||LJLJF---J
                             |L--7#L---7
                             |F--JF-7F7|
                             ||F7#L7||||
                             ||||F7|LJLJ
                             ||||||L---7
                             |LJLJL----J""".stripMargin
  val completedTest = Board(completedTestBoard).parse()
  val completeCost = completedTest.getCost()
  assert(completeCost == 2663193L, s"Expected cost to be 2663193, got $completeCost")

  // Completing the example one before going to the biggie
  val completedExample = exampleBoard.resolve()
  assert(completedExample.isDefined, s"Could not complete example!")
  val exampleCost = completedExample.get.getCost()
  assert(exampleCost == completeCost, s"Expected example cost to be $completeCost, got $exampleCost")
  println("Part 2 test pass, completing real board...")

  val completedReal = real.resolve()
  println(s"Part 2 cost = ${completedReal.map(_.getCost())}")
}

type Cell = (Int, Int)
type Edge = (Cell, Cell)
type Edges = Map[Edge, Option[Boolean]]

case class Trace(c: Char, up: Boolean = false, down: Boolean = false, left: Boolean = false, right: Boolean = false) {
  def get() = c match {
    case '7' => '┐'
    case 'J' => '┘'
    case 'F' => '┌'
    case 'L' => '└'
    case '#' => '▧'
    case '-' => '―'
    case '|' => '│'
    case '.' => '·'
    case c => c
  }

  override def toString() = get().toString
}
object Trace {
  val Broken = Trace('.', true, true, true, true)
  val Blockage = Trace('#')
  val Horizontal = Trace('-', false, false, true, true)
  val Vertical = Trace('|', true, true)
  val TopRight = Trace('L', true, false, false, true)
  val TopLeft = Trace('J', true, false, true)
  val BottomRight = Trace('F', false, true, false, true)
  val BottomLeft = Trace('7', false, true, true)
}

case class Board(
                  input: String,
                  matrix: List[List[Trace]] = List(),
                  width: Int = -1,
                  height: Int = -1
                ) {
  def parse(): Board = {
    val lines = input.split('\n')
    Board(
      input = input,
      height = lines.length,
      width = lines(0).length,
      matrix = lines.map(_.split("").map(toTrace).toList).toList,
    )
  }

  def toTrace(s: String): Trace = {
    s.head match {
      case '.' => Trace.Broken
      case '#' => Trace.Blockage
      case '-' => Trace.Horizontal
      case '|' => Trace.Vertical
      case 'L' => Trace.TopRight
      case 'J' => Trace.TopLeft
      case 'F' => Trace.BottomRight
      case '7' => Trace.BottomLeft
    }
  }

  override def toString(): String = matrix.map(_.map(_.get()).mkString).mkString("\n")

  def equals(to: Board): Boolean = to.toString == toString

  /** Makes a string with both boards side by side */
  def compareTo(to: Board): String = {
    if (height != to.height || width != to.width) throw IllegalStateException("Can't compare differently sized boards yet")
    var rows: List[String] = List()
    for (row <- matrix.indices) {
      val mergedRow = matrix(row).map(_.get()).mkString + "\t" + to.matrix(row).map(_.get()).mkString
      rows = rows :+ mergedRow
    }
    rows.mkString("\n")
  }

  def process(m: List[List[Trace]] = this.matrix): Board = {
    print('.')
    var newMatrix = m
    for (row <- newMatrix.indices) {
      for (col <- newMatrix(row).indices) {
        val trace = newMatrix(row)(col)
        deduce(trace, row, col) match {
          case Some(trace) => {
            newMatrix = withTrace(trace, row, col, newMatrix)
          }
          case None => ()
        }
      }
    }
    val newBoard = this.copy(matrix = newMatrix)
    if (toString() != newBoard.toString()) newBoard.process()
    else {
      println("Finished processing")
      newBoard
    }
  }

  def deduce(t: Trace, row: Int, col: Int): Option[Trace] = {
    val canGoUp = row > 0             && List(Trace.Vertical,   Trace.BottomLeft, Trace.BottomRight,  Trace.Broken).contains(matrix(row-1)(col))
    val canGoDown = row < height - 1  && List(Trace.Vertical,   Trace.TopLeft,    Trace.TopRight,  Trace.Broken).contains(matrix(row+1)(col))
    val canGoLeft = col > 0           && List(Trace.Horizontal, Trace.TopRight,   Trace.BottomRight,  Trace.Broken).contains(matrix(row)(col-1))
    val canGoRight = col < width - 1  && List(Trace.Horizontal, Trace.TopLeft,    Trace.BottomLeft,   Trace.Broken).contains(matrix(row)(col+1))

    t match {
      case Trace.Broken => matchDirection(canGoUp, canGoDown, canGoLeft, canGoRight) match {
        case Some(trace) => Some(trace)
        case None => {
          // These are secondary conditions, we see if there are at least 2 adjacent positions (not counting Trace.Broken)
          val canGoUp = row > 0             && List(Trace.Vertical,   Trace.BottomLeft, Trace.BottomRight).contains(matrix(row - 1)(col))
          val canGoDown = row < height - 1  && List(Trace.Vertical,   Trace.TopLeft,    Trace.TopRight).contains(matrix(row + 1)(col))
          val canGoLeft = col > 0           && List(Trace.Horizontal, Trace.TopRight,   Trace.BottomRight).contains(matrix(row)(col - 1))
          val canGoRight = col < width - 1  && List(Trace.Horizontal, Trace.TopLeft,    Trace.BottomLeft).contains(matrix(row)(col + 1))

          matchDirection(canGoUp, canGoDown, canGoLeft, canGoRight)
        }
      }
      case _ => None
    }
  }

  def matchDirection(canGoUp: Boolean, canGoDown: Boolean, canGoLeft: Boolean, canGoRight: Boolean): Option[Trace] =
    (canGoUp, canGoDown, canGoLeft, canGoRight) match {
      case (true, true, false, false) => Some(Trace.Vertical)
      case (false, false, true, true) => Some(Trace.Horizontal)
      case (true, false, true, false) => Some(Trace.TopLeft)
      case (true, false, false, true) => Some(Trace.TopRight)
      case (false, true, true, false) => Some(Trace.BottomLeft)
      case (false, true, false, true) => Some(Trace.BottomRight)
      case _ => None
    }

  /** Returns print cost in microseconds */
  def getCost(): Long = {
    val costMap = Map(
      Trace.Vertical -> 2L,
      Trace.Horizontal -> 3L,
      Trace.BottomRight -> 5L,
      Trace.BottomLeft -> 7L,
      Trace.TopRight -> 11L,
      Trace.TopLeft -> 13L,
      Trace.Broken -> 0L,
      Trace.Blockage -> 0L,
    )
    var totalCost = 0L
    for (row <- matrix.indices) {
      for (col <- matrix(row).indices) {
        val factor = 1 + row + 1000 * col
        totalCost += factor * costMap(matrix(row)(col))
      }
    }
    totalCost
  }

  /**
   * Part 2 is to complete the board, by forming a single loop over the entire circuit
   *
   * Instead of walking the loop cell by cell, we decide the *connections* between neighboring cells.
   * Each connection is Some(true) (connected), Some(false) (not connected) or None (unknown yet).
   * A (Int, Int) -> (Int, Int) map can't hold this: every cell has 2 partners, and we need the "unknown" state.
   *
   * 1. Start from the tiles we know (initialEdges)
   * 2. Apply "every cell has exactly 2 connections" until nothing changes (propagate)
   * 3. If the connections closed a loop smaller than the board, we guessed wrong (hasSmallLoop)
   * 4. Otherwise guess an unknown connection, and backtrack if that leads to a contradiction (search)
   */
  def resolve(): Option[Board] = search(initialEdges()).map(toBoard)

  /** Every cell that must be part of the loop */
  lazy val cells: List[Cell] = (for {
    r <- matrix.indices
    c <- matrix(r).indices
    if at(r, c) != Trace.Blockage
  } yield (r, c)).toList

  /** The connection between a and b gets the same key no matter which side we look from */
  def edge(a: Cell, b: Cell): Edge = if (Ordering[Cell].lt(a, b)) (a, b) else (b, a)

  /**
   * The 4 neighbors of p, in the same order as matchDirection's parameters (up, down, left, right),
   * each with "does a trace point towards that neighbor?". All the index juggling lives here.
   */
  def neighbors(p: Cell): List[(Cell, Trace => Boolean)] = {
    val (r, c) = p
    List(
      ((r - 1, c), _.up),
      ((r + 1, c), _.down),
      ((r, c - 1), _.left),
      ((r, c + 1), _.right),
    )
  }

  def edgesOf(p: Cell): List[Edge] = neighbors(p).map((q, _) => edge(p, q))

  def initialEdges(): Edges = {
    var edges: Edges = Map()
    for (p <- cells; (q, pointsThere) <- neighbors(p)) {
      val e = edge(p, q)
      val value =
        if (!inside(q) || at(q) == Trace.Blockage) Some(false)
        else if (at(p) == Trace.Broken) edges.getOrElse(e, None)
        else Some(pointsThere(at(p)))
      edges = edges.updated(e, value)
    }
    edges
  }

  /** Same logic for part 1, but for edges. None = contradiction (wrong guess somewhere) */
  def propagate(start: Edges): Option[Edges] = boundary {
    var edges = start
    var changed = true
    while (changed) {
      changed = false
      for (p <- cells) {
        val around = edgesOf(p)
        val on = around.count(e => edges(e).contains(true))
        val unknown = around.filter(e => edges(e).isEmpty)

        if (on > 2 || on + unknown.size < 2) boundary.break(None)

        if (unknown.nonEmpty && on == 2) {
          // already has its 2 connections, the rest are off
          unknown.foreach(e => edges = edges.updated(e, Some(false)))
          changed = true
        } else if (unknown.nonEmpty && on + unknown.size == 2) {
          // needs every remaining option to reach 2
          unknown.foreach(e => edges = edges.updated(e, Some(true)))
          changed = true
        }
      }
//      println(edgesToString(edges))
    }
    Some(edges)
  }

  private def edgesToString(edges: Edges): String =
    matrix.indices.map { r =>
      matrix(r).indices.map { c =>
        if (at(r, c) == Trace.Blockage) Trace.Blockage.get()
        else {
          val List(up, down, left, right) = edgesOf((r, c)).map(e => edges(e).contains(true))
          matchDirection(up, down, left, right).map(_.get()).getOrElse(Trace.Broken.get())
        }
      }.mkString
    }.mkString("\n")

  /** Checks if connections close a loop that doesn't cover the whole board */
  def hasSmallLoop(edges: Edges): Boolean = {
    // Union-find algo -> group cells that are connected; connecting two cells already in the same group closes a loop
    val group = mutable.Map[Cell, Cell]()
    def root(p: Cell): Cell = {
      var x = p
      while (group.getOrElse(x, x) != x) x = group(x)
      x
    }
    val closing = edges.collectFirst {
      case ((a, b), Some(true)) if {
        val (ra, rb) = (root(a), root(b))
        if (ra == rb) true else { group(ra) = rb; false }
      } => a
    }
    closing match {
      case None => false
      case Some(a) =>
        val r = root(a)
        cells.count(p => root(p) == r) < cells.size
    }
  }

  def search(start: Edges): Option[Edges] =
    propagate(start).flatMap { edges =>
      if (hasSmallLoop(edges)) None
      else cells.iterator.flatMap(edgesOf).find(e => edges(e).isEmpty) match {
        case None => Option.when(toBoard(edges).isComplete())(edges) // all decided: your check confirms it
        case Some(guess) =>
          search(edges.updated(guess, Some(true)))
            .orElse(search(edges.updated(guess, Some(false))))
      }
    }

  def toBoard(edges: Edges): Board = {
    val newMatrix = matrix.indices.toList.map { r =>
      matrix(r).indices.toList.map { c =>
        if (at(r, c) == Trace.Blockage) Trace.Blockage
        else {
          val List(up, down, left, right) = edgesOf((r, c)).map(e => edges(e).contains(true))
          matchDirection(up, down, left, right).get
        }
      }
    }
    copy(matrix = newMatrix)
  }

  def at(r: Int, c: Int): Trace = matrix(r)(c)
  def at(t: (Int, Int)): Trace = matrix(t._1)(t._2)

  private def withTrace(t: Trace, r: Int, c: Int, m: List[List[Trace]] = matrix): List[List[Trace]] = {
    var newRow = m(r)
    newRow = newRow.updated(c, t)
    m.updated(r, newRow)
  }

  def isComplete(m: List[List[Trace]] = matrix): Boolean = {
    val cells = for {
      r <- m.indices
      c <- m(r).indices
      if at(r, c) != Trace.Blockage
    } yield (r, c)

    if (cells.isEmpty || cells.exists((r, c) => at(r, c) == Trace.Broken)) return false

    val start = cells.head

    @tailrec
    def walk(prev: (Int, Int), cur: (Int, Int), steps: Int): Boolean =
      if (cur == start) steps == cells.size // looped
      else if (steps > cells.size) false
      else links(cur).filterNot(_ == prev) match {
        case List(next) => walk(cur, next, steps + 1)
        case _ => false
      }

    links(start) match {
      case List(first, _) => walk(start, first, 1)
      case _ => false
    }
  }

  def inside(p: (Int, Int)): Boolean =
    p._1 >= 0 && p._1 < height && p._2 >= 0 && p._2 < width

  /** Neighbors that p really connects to (both tiles must point at each other) */
  def links(p: (Int, Int)): List[(Int, Int)] = {
    val (r, c) = p
    val t = at(p)
    List(
      Option.when(t.up)((r - 1, c)).filter(q => inside(q) && at(q).down),
      Option.when(t.down)((r + 1, c)).filter(q => inside(q) && at(q).up),
      Option.when(t.left)((r, c - 1)).filter(q => inside(q) && at(q).right),
      Option.when(t.right)((r, c + 1)).filter(q => inside(q) && at(q).left),
    ).flatten
  }

  /** Checks if node a can connect with b */
  def connects(a: (Int, Int), b: (Int, Int)): Boolean = {
    val (r1, c1) = a
    val (r2, c2) = b
    val t1 = at(a)
    val t2 = at(b)
    (
      (c1 == c2 && r1 < r2 && t1.down && t2.up) ||
        (c1 == c2 && r2 < r1 && t1.up && t2.down) ||
        (r1 == r2 && c1 > c2 && t1.left && t2.right) ||
        (r1 == r2 && c2 > c1 && t1.right && t2.left)
      )
  }
}