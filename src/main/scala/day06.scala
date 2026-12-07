package org.yago.advent

import scala.annotation.tailrec
import scala.io.Source
import scala.util.{Failure, Success, Try, Using}

val testInput: Seq[(String, Int)] = Seq(
  ("""7-8
    |6-9,8
    |1-4,6
    |5-7,6,2
    |9-2,4
    |3-1
    |8-3""".stripMargin -> 6),
  ("""7-8,12
    |6-9,8
    |1-4,6
    |5-7,6,2,11
    |9-2,4
    |3-1,13
    |2-10
    |10-21,11
    |11-22,12
    |12-23,16
    |13-3,14,17
    |14-15,18,8
    |15-16,19,7
    |16-24,20,12
    |18-17,19
    |20-19,25
    |22-21,23
    |24-25,23
    |8-3""".stripMargin -> 7), // Made up input to help debug bigger graphs
)

/**
 * 4--9--2
 * |  |  |
 * 1--6--5
 * |  |  |
 * 3--8--7
 *
 *
 * 4--9--2--10--21
 * |  |  |  |   |
 * 1--6--5--11--22
 * |  |  |  |   |
 * 3--8--7--12--23
 * |  |  |  |   |
 * 13-14-15-16--24
 * |  |  |  |   |
 * 17-18-19-20--25
 */

/**
 * Initial reasoning - we have an undirected graph, which is supposed to be always a square, and
 * we have to just output whatever's exactly in the middle.
 * We could count "distance to an edge" and just take the node that has the biggest one, let's try it
 */

@main
def daySix(): Unit = {
  // Part 1 - find middle node
  testInput.foreach(t => {
    val test = Graph(t._1)
    test.parseInput()
    test.calculateEdgeDistances()
    assert(test.middleNode == t._2, s"Expected node ${t._2}, got ${test.middleNode}")
    println(s"Middle node: ${test.middleNode}")
    val start = test.nodes.collect { case (idx, node) if node.connections.length == 2 => idx }.head
    test.setAllCoordinates(start, (0, 0))
    test.mirrorMatrixVert()
    test.mirrorMatrixDiag()
    println("----")
    test.logMatrix()
  })
  println("Test pass! Running on real input")
  Using(Source.fromFile("src/main/scala/day06input.txt")) { source =>
    val in = source.getLines().mkString("\n")
    val real = Graph(in)
    real.parseInput()
    real.calculateEdgeDistances()
    val corners = real.nodes.collect { case (idx, node) if node.connections.length == 2 => idx }.toSeq
    val start = corners(1) // Trial and error - taking the second corner makes the anchor nodes below align
    real.setAllCoordinates(start, (0, 0))
    real
  } match {
    case Failure(ex) => throw ex
    case Success(real) => {
      println(s"Calculated middle node -> ${real.middleNode}")

      // Debug - trying to align matrix with anchor nodes
//      test.mirrorMatrixVert()
//      test.mirrorMatrixDiag()

      // Part 2 - calculate offset in relation to current coordinates
      // Node(1) -> (47, 30)
      val c1 = real.nodes(1).coordinates
      val offset1 = (c1.get._1 - 47, c1.get._2 - 30)
      println(s"Offset node1: $offset1")
      // Node(2) -> (29, 59)
      val c2 = real.nodes(2).coordinates
      val offset2 = (c2.get._1 - 29, c2.get._2 - 59)
      println(s"Offset node2: $offset2")
      // Node(3) -> (56, 35)
      val c3 = real.nodes(3).coordinates
      val offset3 = (c3.get._1 - 56, c3.get._2 - 35)
      println(s"Offset node3: $offset3")

      assert(offset1 == offset2 && offset2 == offset3, "Offsets misaligned, need to choose a different starting node to set coordinates, or flip matrix")
      println("Anchors aligned!")

      // Now that anchors are aligned, we just need to find node 2026 and apply the offset to find its coordinate
      val target = real.nodes(2026)
      println(s"Target node ${target.code} at ${target.coordinates.get}")
      val offsetTarget = (target.coordinates.get._1 - offset1._1, target.coordinates.get._2 - offset1._2)
      println(s"Target + offset -> $offsetTarget")
    }
  }
}

case class Graph(in: String) {
  var nodes: Map[Int, Node] = Map()
  var middleNode: Int = -1
  var depth = 0
  var matrix: Array[Array[Int]] = Array()

  case class Node(code: Int) {
    var connections: List[Int] = List()
    var edgeDistance: Int = -1
    var coordinates: Option[(Int, Int)] = None

    def addConnection(other: Node): Unit = {
      connections = (connections :+ other.code).distinct
      if (connections.length > 4) throw IllegalStateException(s"Node can't have more than 4 connections. $code now has ${connections}")
      ()
    }

    def log() = println(s"[$code] -> ${connections.mkString(", ")} [edgeDistance=${edgeDistance}]")
  }

  def parseInput(): Unit = {
    val nodeMap = in
      .split("\n")
      .toList
      .map(line => line.split("-").toList.match {
        case List(a, b) => a.toInt -> b.split(",").map(_.toInt).toList
        case _ => throw IllegalArgumentException("malformed input")
      })
      .toMap
    nodeMap.foreach((code, links) => {
      val node = getOrInsert(code)
      for (i <- links.indices) {
        val link = getOrInsert(links(i))
        node.addConnection(link)
        link.addConnection(node)
      }
    })
    val n = Math.sqrt(nodes.size).toInt
    matrix = Array.fill(n, n)(-1)
    println("Input parsed")
  }

  def logMatrix(): Unit = {
    val colWidth = matrix.flatten.map(_.toString.length).max + 2
    matrix.foreach { row =>
      println(row.map(cell => String.format(s"%${colWidth}s", cell.toString)).mkString)
    }
  }

  private def getOrInsert(code: Int): Node = {
    nodes.get(code) match {
      case Some(c) => c
      case None => {
        val newNode = Node(code)
        nodes = nodes + (code -> newNode)
        newNode
      }
    }
  }

  /**
   * Calculates distance to an edge for every node. If node only has 2 or 3 connections, the distance is zero
   *
   * We first zero out all nodes that have less than 4 connections, all the others get edgeDistance 1
   * Then, for each node, set their edgeDistance to 1 + the min of their neighbors (innermost will become 2)
   * Repeat this process until there's no change
   */
  def calculateEdgeDistances() = {
    // First pass
    print("Calculating edge distances")
    nodes.foreach { (_, node) =>
      node.connections match {
        case List(_, _, _, _) => {
          node.edgeDistance = 1
          middleNode = node.code
        }
        case _ => node.edgeDistance = 0
      }
    }
    val border = nodes.toList.map(_._2).count(n => n.edgeDistance == 0)
    println(s"\nNumber of border nodes = $border")
    assert(border == Math.sqrt(nodes.size).toInt * 4 - 4, "inconsistent amount of border nodes")
    // Second pass
    var cur = 1
    @tailrec
    def loop(): Unit = {
      print(".")
      var changed = false
      var seen: Set[Int] = Set()
      nodes.collect {
        case (_,node) if node.edgeDistance == cur => {
          val minNeighbor = node.connections
//            .collect{ case c if !seen.contains(c) => c }
            .map(c => nodes(c))
            .map(n => {
              if (seen.contains(n.code)) n.edgeDistance - 1
              else n.edgeDistance
            })
            .min
          if (node.edgeDistance < minNeighbor + 1) {
            changed = true
            node.edgeDistance = minNeighbor + 1
            middleNode = node.code
            depth = node.edgeDistance
            seen = seen + node.code
          }
        }
      }
      if (depth > nodes.size) {
        print("\n")
        throw IllegalStateException("something broken")
      }
      cur += 1
      if (changed) loop()
    }
    loop()
    print("\n")
//    logNodes()
  }

  /**
   * Part two - we need to set the coordinates of each node in the grid
   *
   * - There are 4 nodes connected to only 2 other nodes (the ones in the corner) -> their coordinates are fixed
   *     - (0,0), (0,N), (N,0), (N,N)
   * - The nodes only connected to 3 nodes are border ones, we can walk from (0,0) to one of their 2 nodes arbitrarily
   * until we find (0,N), and same for the other node, until (N,0)
   * - We do the same for the remaining node of (0,N) until (N,N), then the same for (N,0), and in the end we should meet
   * the (N,N) node with its coordinate set.
   *
   * We can then repeat this process starting at the node shared between (0,1) and (1,0)
   * - Excluding nodes with coordinates already set
   * - Until the node shared between those is the middle node
   */
  def setAllCoordinates(start: Int, initialCoordinates: (Int, Int), prevLayerX: Option[Int] = None): Unit = {
    nodes.get(start) match {
      case None => throw IllegalStateException("wut")
      case Some(node) => {
        setCoordinates(node, Some(initialCoordinates))
        val neighbors = node.connections.map(nodes.get).collect { case Some(n) if n.coordinates.isEmpty => n }
        if (neighbors.length != 2) throw IllegalStateException(s"Initial node $start at $initialCoordinates does not have exactly 2 valid neighbors (${neighbors})")
        // Now, here I need to establish a rule on how to decide which of the 2 nodes is n1 and which is n2
        // We're determining we'll expand n2 vertically and n1 horizontally, arbitrarily, but this decision needs to be
        // kept for innermost layers. List(n1, n2) = neighbors would make it random, and each inner matrix might be inverted
        // in relation to the previous one.
        // To decide which node is n1, we'll need to receive one of the third elements of the previous layer and check that
        // it's connected to the one we'll expand in its orientation
        val List(n1, n2) = prevLayerX match {
          case None => neighbors // order doesn't matter for the first one
          case Some(prevX) => {
            val prevNode = nodes(prevX)
            val connected = neighbors.collect { case n if n.connections.contains(prevNode.code) => n }
            if (connected.isEmpty) throw IllegalStateException(s"Couldn't find node to continue expansion. None of $neighbors are connected to ${prevNode}")
            val other = neighbors.collect { case n if n.code != connected.head.code => n }
            List(connected.head, other.head)
          }
        }
        setCoordinates(n1, Some((initialCoordinates._1, initialCoordinates._2 + 1)))
        setCoordinates(n2, Some((initialCoordinates._1 + 1, initialCoordinates._2)))
        val x0 = 0
        val x1 = (Math.sqrt(nodes.size)).toInt
        // Downward
        val n3 = expand(n1, false, x1 - 2 - 2 * node.edgeDistance)
        val n4 = expand(n2, true, x1 - 2 - 2 * node.edgeDistance)
        // For each above, return last node (n3, n4), and expand on them, expansion of n3 should go 1 further to get the node in the corner
        expand(n3, true, x1 - 1 - 2 * node.edgeDistance)
        expand(n4, false, x1 - 2 - 2 * node.edgeDistance)
        // Get node shared by n1 and n2, and call setAllCoordinates on it
        val shared = n1.connections.map(nodes.get).collect {
          case Some(sh) if n2.connections.contains(sh.code) && sh.edgeDistance == n1.edgeDistance + 1 => sh
        }
        assert(shared.length == 1, s"Must have only 1 shared node between $n1 and $n2, got $shared")
        val nextCoords = (initialCoordinates._1 + 1, initialCoordinates._2 + 1)
        if (shared.head.code == middleNode) {
          setCoordinates(shared.head, Some(nextCoords))
          println("Finished setting all coordinates!")
          logMatrix()
        } else {
          // Get the third horizontal element and third vertical element
          val n1Next = nodes(matrix(n1.coordinates.get._1)(n1.coordinates.get._2 + 1))
          setAllCoordinates(shared.head.code, initialCoordinates = nextCoords, prevLayerX = Some(n1Next.code))
        }
      }
    }
  }

  @tailrec
  private def expand(n: Node, vertical: Boolean, limit: Int): Node = {
    if (limit == 0) return n
    val neighbors = n.connections
      .map(nodes.get)
      .collect { case Some(a) if a.coordinates.isEmpty && a.edgeDistance == n.edgeDistance => a }
    assert(neighbors.length == 1, s"Need 1 neighbor in expansion for $n, got $neighbors")
    val List(a) = neighbors
    if (!vertical) setCoordinates(a, Some((n.coordinates.get._1, n.coordinates.get._2 + 1)))
    else setCoordinates(a, Some((n.coordinates.get._1 + 1, n.coordinates.get._2)))
    expand(a, vertical, limit - 1)
  }

  private def setCoordinates(n: Node, coordinates: Option[(Int, Int)]) = {
    n.coordinates = coordinates
    matrix(coordinates.get._1)(coordinates.get._2) = n.code
//    logMatrix()
    nodes.updated(n.code, n)
  }

  def mirrorMatrixDiag(): Unit = {
    val n = matrix.length
    for (i <- 0 until n) {
      for (j <- 0 until i) {
        swap(i, j, j, i)
      }
    }
  }

  def mirrorMatrixVert(): Unit = {
    val n = matrix.length
    for (i <- 0 to n / 2) {
      for (j <- 0 until n) {
        swap(i, j, n-i-1, j)
      }
    }
  }

  private def swap(a: Int, b: Int, c: Int, d: Int): Unit = {
    val x = nodes(matrix(a)(b))
    nodes = nodes.updated(matrix(a)(b), nodes(matrix(c)(d)))
    nodes = nodes.updated(matrix(c)(d), x)
    val aux = matrix(a)(b)
    matrix(a)(b) = matrix(c)(d)
    matrix(c)(d) = aux
  }

  def logNodes() = nodes.toList.map(_._2).sortBy(_.edgeDistance).foreach(_.log())
}