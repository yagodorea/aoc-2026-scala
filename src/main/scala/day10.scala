package org.yago.advent

import scala.collection.mutable
import scala.io.Source
import scala.math.Ordered.orderingToOrdered
import scala.util.Using

@main
def dayTen(): Unit = {
  // Part 1 - BFS for each robot, then multiply the results

  val testInput =
    """###################
      |#@#...#@....#@....#
      |#.#.#.#.###.#.#####
      |#...#.#.#.#.#.#...#
      |#.#####.#.#.#.#.#.#
      |#....S#...#S#...#S#
      |###################
      |
      |#########################
      |#@..#.#@....#@..#.#@....#
      |#.###.#.#####.#.#.#####.#
      |#.....#.#...#.#.#.#.#...#
      |#####.#.#.###.###.#.#.###
      |#....S#....S#....S#....S#
      |#########################
      |
      |#########################
      |#@..#...#@....#.#@......#
      |#.#.#.#.#.#####.#.#.#####
      |#.#...#.#.#.....#.#.....#
      |#.#######.#.###.#.#####.#
      |#...#...#.#...#.#.#...#.#
      |#.#.#.###.###.#.#.###.#.#
      |#.#....S#.....#S#...#..S#
      |#########################""".stripMargin
  val testGrids = testInput.split("\n\n").map(g => Grid(g))
//  val points = List((0,0), (1,1), (2,1))
//  points.foreach{ p => println(s"Links from $p => ${grids(0).paths(p)}") }
  val testCosts = testGrids.map(_.calculateCost()).toList
  assert(testCosts == List(28, 36, 48), s"Wrong costs calculated for tests, got $testCosts")
  println(s"Test costs = ${testCosts.mkString(", ")}. Product = ${testCosts.product}")

  val realInput = Using(Source.fromFile("src/main/scala/day10input.txt"))(_.mkString).get
  val realGrids = realInput.split("\n\n").map(g => Grid(g))
  val realCosts = realGrids.map(_.calculateCost())
  println(s"Real input costs = ${realCosts.mkString(", ")}. Product = ${realCosts.map(_.toLong).product}")

//  println(testGrids(0))
//  println(testGrids(0).swap(Map((1,1) -> (2,1), (2,1) -> (1,1), (2,2) -> (2,3), (2,3) -> (2,2))))

//  val testPaths = testGrids.map(_.broadcast())
//  println(s"Test paths:\n${testPaths.map(_.mkString).mkString("\n")}")
//  println(s"Test answer = ${testPaths.map(_.length).product}")
//  println(s"Running on real input:")
//
//  val realPaths = realGrids.map(_.broadcast())
//  println(s"Real paths:\n${realPaths.map(_.mkString).mkString("\n")}")
//  println(s"Real answer = ${realPaths.map(_.length).product}")

  testGrids.foreach(g => println(s"Test path = ${g.broadcastAstar()}"))
  val totalCost = realGrids.map { g =>
    val t = System.nanoTime()
    val p = g.broadcastAstar()
    println(s"Real path length ${p.length} [${(System.nanoTime() - t) / 1000000} ms]")
    p.length
  }.product
  println(s"Total cost = $totalCost")
}

case class Blob(t: String) {
  override def toString(): String = t
}
object Blob {
  val Path = Blob(".")
  val Crystal = Blob("#")
  val Robot = Blob("@")
  val Shelter = Blob("S")
}

case class Grid(input: String) {
  type Pos = Grid.Pos
  type Branch = Grid.Branch

  var matrix: List[List[Blob]] =
    input.split("\n").map(line => line.split("").map(Blob).toList).toList
  var robotPositions: IndexedSeq[Pos] = IndexedSeq()

  def calcRobotPositions(): Unit =
    robotPositions = for {
      r <- matrix.indices
      c <- matrix(r).indices
      if (at((r, c)) == Blob.Robot)
    } yield (r, c)

  calcRobotPositions()

  /** Returns the possible paths from a position */
  def paths(from: Pos): List[Pos] = {
    at(from) match {
      case Blob.Crystal => List()
      case _ =>
        List(
          (from._1 + 1, from._2),
          (from._1 - 1, from._2),
          (from._1, from._2 + 1),
          (from._1, from._2 - 1),
        ).filter(canGo)
    }
  }

  def at(pos: Pos): Blob = matrix(pos._1)(pos._2)
  def exists(pos: Pos): Boolean = pos._1 > 0 && pos._1 < matrix.size && pos._2 > 0 && pos._2 < matrix.head.size
  def canGo(to: Pos): Boolean = exists(to) && at(to) != Blob.Crystal
  def move(from: Pos, dir: Move) = {
    val to = from + dir.delta
    if (canGo(to)) to
    else from // Stay in place if can't move there
  }
  def opposite(dir: Move): Move = dir match {
    case Move.Down => Move.Up
    case Move.Up => Move.Down
    case Move.Left => Move.Right
    case Move.Right => Move.Left
  }

  /**
   * Main walk function. Carries a mutable set of seen locations to avoid looping, and another set of branches
   */
  def walk(from: Pos, seen: mutable.Set[Pos], branches: mutable.Map[Int, Branch], branchNumber: Int = 0): Unit = {
    if (seen.contains(from)) return
    seen.add(from)
    if (branches.isEmpty) branches.addOne(0 -> mutable.ArrayBuffer(from)) // Adds the first node in the first execution
    else branches(branchNumber) += from

    // End if ends in a shelter
    if (at(from) == Blob.Shelter) return

    val availablePaths = paths(from).filter(p => !seen.contains(p))
    if (availablePaths.isEmpty) return
    if (availablePaths.length > 1) {
      // branching branch
      availablePaths.takeRight(availablePaths.length - 1).foreach { path =>
        val newBranch = mutable.ArrayBuffer.from(branches(branchNumber))
        val newBranchNumber = branches.size
        branches.addOne(newBranchNumber -> newBranch)
        walk(path, seen, branches, newBranchNumber)
      }
    }
    // main path continues on original branchNumber
    walk(availablePaths.head, seen, branches, branchNumber)
  }

  def calculateCost(): Int = {
    val pathsEndingInShelter = resolvePaths()
    pathsEndingInShelter.map(_.size-1).sum
  }

  def resolvePaths(): List[Branch] = {
    // Run the DFS and take the smallest branch that ends in a shelter (no dead end)
    robotPositions.map { robot =>
      val seen: mutable.Set[Pos] = mutable.Set()
      val branches: mutable.Map[Int, Branch] = mutable.Map()
      walk(robot, seen, branches)
      val pathsEndingInShelter = branches.filter((_, branch) => at(branch.last) == Blob.Shelter).values.toList
      if (pathsEndingInShelter.size > 1) throw IllegalStateException(s"More than one path leading to shelter. $pathsEndingInShelter")
      pathsEndingInShelter.head
    }.toList
  }

  /**
   * Part 2 - everyone moves at the same time!
   * Broadcast mode basically controls multiple robots in a Grid at the same time
   * In order for it to work, we need a decision engine, because robots can get trapped if we move
   * naively (eg.: moving the first robot to the shelter in the first example would trap the second one)
   *
   * Approach:
   * 1. Find the proper path for each robot (Part 1)
   * 2. For each step, determine the cost of moving in each direction for each robot
   * 3. Choose direction by minimizing cost
   */
  def broadcast(steps: Int = 1, moves: mutable.ArrayBuffer[(Move, Int)] = mutable.ArrayBuffer()): String = {
    val paths = resolvePaths()
    var t0 = System.nanoTime()
    type Entry = (Seq[(Pos, Int)], Seq[Move]) // 1 pos for each robot (+ how long they're drifting for), plus the movement trail
    def calcDrift(a: Pos, b: Pos, idx: Int, driftingFor: Int): Int = {
      val before = a.dist(paths(idx).last)
      val after = b.dist(paths(idx).last)
      if (after >= before) driftingFor + 1
      else 0
    }
    def isDriftingForTooLong(robot: (Pos, Int), idx: Int): Boolean = robot._2 > paths(idx).length // if best path is N-long, and we're drifting for more than N/2 steps, prune
    val bfsQ: mutable.Queue[Entry] = mutable.Queue((paths.map(p => (p.head, 0)), Seq()))
    var result: Option[Seq[Move]] = None
    var depth = 0
    val snapshots: mutable.Set[Seq[(Pos)]] = mutable.Set()
    println("BFS searching...")
    while (bfsQ.nonEmpty && result.isEmpty) {
      val (positions, trail) = bfsQ.dequeue()
      snapshots.add(positions.map(_._1))
//      println(trail.mkString(""))
      if (trail.length > depth) {
        depth = trail.length
        if (depth % 10 == 0) println(s"Depth: $depth [${(System.nanoTime() - t0) / 1e6} ms]")
        t0 = System.nanoTime()
      }
//      bfsQ.remove(0)
      List(Move.Up, Move.Down, Move.Left, Move.Right).map { dir =>
        val newTrail = trail :+ dir
        val nextPositions = positions.zipWithIndex.map { (v, idx) => {
          val (pos, drift) = v
          val to = move(pos, dir)
          (to, calcDrift(pos, to, idx, drift))
        }}
        /**
         * The solution works as is, but is very slow, the solution space is terribly large
         * So we'll try some optimizations:
         * 1. Track for how long each robot is drifting away from the objective. Prune branches in which some robot is wandering for too long
         */
        if (!snapshots.contains(nextPositions.map(_._1)) && !nextPositions.zipWithIndex.forall(isDriftingForTooLong)) {
          if (nextPositions.forall((nxt, _) => at(nxt) == Blob.Shelter)) {
            result = Some(newTrail)
          }
          else if (!nextPositions.zipWithIndex.forall((pos, idx) => positions(idx)._1 == pos._1)) { // don't go deeper if no piece moved
            bfsQ.enqueue((nextPositions, newTrail))
          }
        }
      }
    }
    println("Done!")
    result.getOrElse(List("")).mkString
  }

  /**
   * The function above doesn't work for the challenge input - 12 robots moving at once generates
   * an explosion in the state space that makes it just too large for naive BFS, even with the heuristic improvements
   *
   * Trying A* over the combined state (one position per robot).
   * Heuristic: the robot that's furthest from a shelter needs at least that many moves, so the first finished state we pop is a shortest solution.
   */
  def broadcastAstar(): String = {
    val distToShelter = shelterDistances()
    def maxDist(state: Seq[Pos]): Int = state.map(distToShelter).max

    val start: Seq[Pos] = robotPositions
    val cost = mutable.Map(start -> 0) // best known number of moves to reach a state
    val cameFrom = mutable.Map[Seq[Pos], (Seq[Pos], Move)]() // used to rebuild the trail
    val open = mutable.PriorityQueue((maxDist(start), 0, start))(using Ordering.by[(Int, Int, Seq[Pos]), Int](-_._1)) // heuristic, cost, state

    def trail(end: Seq[Pos]): String = {
      val moves = mutable.ListBuffer[Move]()
      var s = end
      while (cameFrom.contains(s)) {
        val (prev, m) = cameFrom(s)
        moves.prepend(m)
        s = prev
      }
      moves.mkString
    }

    while (open.nonEmpty) {
      val (_, g, state) = open.dequeue()
      if (g == cost(state)) { // skip outdated queue entries
        if (state.forall(at(_) == Blob.Shelter)) return trail(state)
        for (dir <- List(Move.Up, Move.Down, Move.Left, Move.Right)) {
          val next = state.map(move(_, dir))
          if (!cost.contains(next) || g + 1 < cost(next)) {
            cost(next) = g + 1
            cameFrom(next) = (state, dir)
            open.enqueue((g + 1 + maxDist(next), g + 1, next))
          }
        }
      }
    }
    throw IllegalStateException("No solution")
  }

  /** returns a map of each cell to the nearest shelter (one BFS starting from all shelters at once) */
  def shelterDistances(): Map[Pos, Int] = {
    val dist = mutable.Map[Pos, Int]()
    val q = mutable.Queue[Pos]()
    for (r <- matrix.indices; c <- matrix(r).indices if at((r, c)) == Blob.Shelter) {
      dist((r, c)) = 0
      q.enqueue((r, c))
    }
    while (q.nonEmpty) {
      val p = q.dequeue()
      for (next <- paths(p) if !dist.contains(next)) {
        dist(next) = dist(p) + 1
        q.enqueue(next)
      }
    }
    dist.toMap
  }

  /**
   * Calculate the cost of moving in a given direction, given a robot path.
   * If the movement is along the path, cost=0
   * If it stays in place, cost=1
   * Otherwise, cost=2
   * Cost is just the distance between the second node and wherever the robot moved to
   */
  def calculateCostOfMoving(robotPath: Branch, dir: Move): Int = {
    val start = robotPath.head
    val end = move(start, dir)
    val target = robotPath(1)
    end.dist(target)
  }

  /** Returns the current matrix with the positions swapped according to the map */
  def swap(changes: Map[Pos, Pos]): Grid = {
    val newGrid = Grid("")
    val newMatrix = matrix.zipWithIndex.map { case (line, row) => {
      line.zipWithIndex.map { case (node, col) => {
        if (changes.contains((row, col))) at(changes((row, col)))
        else node
      }}
    }}
    newGrid.matrix = newMatrix
    newGrid.calcRobotPositions()
    newGrid
  }

  override def toString(): String = {
    val hash = matrix.hashCode()
    s"Matrix ${Math.abs(hash).toString.takeRight(5)}\n" + matrix.map(lines => lines.mkString("")).mkString("\n")
  }
}

extension [A](t1: (A, A))(using num: Numeric[A])
  def +(t2: (A, A)): (A, A) =
    (num.plus(t1._1, t2._1), num.plus(t1._2, t2._2))
  def -(t2: (A, A)): (A, A) =
    (num.minus(t1._1, t2._1), num.minus(t1._2, t2._2))
  def dist(t2: (A, A)): A =
    num.plus(num.abs(num.minus(t1._1, t2._1)), num.abs(num.minus(t1._2, t2._2)))

object Grid {
  type Pos = (Int, Int)
  type Branch = mutable.ArrayBuffer[Pos]
}


case class Move(delta: Grid.Pos) {
  override def toString = delta match {
    case Move.Up.delta => "U"
    case Move.Down.delta => "D"
    case Move.Left.delta => "L"
    case Move.Right.delta => "R"
    case _ => delta.toString()
  }
}

object Move {
  val Up = Move((-1, 0))
  val Down = Move((1, 0))
  val Left = Move((0, -1))
  val Right = Move((0, 1))
}
