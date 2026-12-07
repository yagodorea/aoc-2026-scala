package org.yago.advent

import scala.annotation.tailrec
import scala.io.Source
import scala.util.{Failure, Success, Using}
import scala.util.control.Breaks._
import breeze.linalg.*

/**
 * X is at 123,456 means that location X is at coordinates 123,456.
 * Y is -2,+8 from X means that location Y's coordinates can be found by starting at location X and then going -2,+8 from there. (So, if X were at 123,456, then Y would be at 121,464.)
 * Z is between X and Y means that location Z is exactly halfway between locations X and Y. (So, if X were at 123,456 and Y were at 121,464, then Z would be at 122,460.)
 */

val testInputDay7 = (
  """A is at 10606,13707
    |B is +17,-161 from A
    |C is -91,+60 from D
    |E is at 10379,13888
    |G is +0,-0 from H
    |SHOVEL is between F and C
    |F is at 9960,13817
    |D is between E and B""".stripMargin -> (10185,13797)
)


case class Node(
  code: String,
  location: Option[(Int, Int)] = None, // is at
  offset: Map[String, (Int, Int)] = Map(), // is (x,y) from A
  between: Set[(String, String)] = Set(), // between A and B
  isSameAs: Set[String] = Set() // Location matches A
)

@main
def daySeven(): Unit = {
  // Part 1
  /**
   * Strategy - create a data model that can store these instructions and a location tuple
   * Our parser will fill in each node, and a second function will interpret the nodes to fill in the locations
   */
  val test = parse(testInputDay7._1)
//  test.foreach(println)
  val filled = fill(test, "SHOVEL")
//  filled.foreach(println)
  assert(filled("SHOVEL").location.contains((10185, 13797)))

  println("Test pass! Running on real input")
  Using(Source.fromFile("src/main/scala/day07input.txt")) { source =>
    val in = source.getLines().mkString("\n")
    val real = parse(in)
    (fill(real, "SHOVEL"), in)
  } match {
    case Failure(ex) => throw ex
    case Success((realFilled, in)) => {
      println(s"Shovel location ->> ${realFilled("SHOVEL").location.get}")
      /**
       * Part 2 introduces a major complication
       *
       * We need to find X, but the only instruction for X is that "X is between WPFVPJ and WQRH"
       * But WPFVPJ and WQRH aren't defined anywhere. The only clue we have is that "BBPB is between WPFVPJ and WQRH" also
       *
       * So we need to add another rule in the node, where node A can share location with node B, if their instructions
       * are identical (either they are between the same nodes, or they are the same offset of the same node)
       *
       * Additionally, "NMFVVF is -31,+179 from BBPB", and "NMFVVF is -31,+179 from HQTN", so when parsing the input, we
       * can also add both node A and node B when A is x offset from B
       *
       * We also need to allow multiple offset entries so that a node can have a relative distance to more than 1 node, same for between
       *
       * The insight here is that this can be modeled as a set of linear equations:
       * 1. A is at (x,y) -> A = c
       * 2. A is dx,dy from B -> A - B = d
       * 3. C is between A and B -> 2Z - A - B = 0
       *
       * So the easiest way is to just model the system and solve it
       */
//      val foundX = fill(realFilled, "X")
//      println(s"X location ->> ${foundX("X").location}")

      // Solving as a linear system
      sealed trait Equation
      object Equation {
        case class At(a: String, x: Int, y: Int) extends Equation // a at x,y
        case class Delta(a: String, b: String, dx: Int, dy: Int) extends Equation // a dx,dy from b
        case class Between(a: String, b: String, c: String) extends Equation // a between b and c
      }
      def parseAsEquation(in: String): (List[Equation], Set[String]) = {
        var codes: Set[String] = Set()
        val eqs = in.split('\n').map {
          case line if line.contains("is at") => {
            val List(a, location) = line.split(" is at ").toList
            val List(x, y) = location.split(",").map(_.toInt).toList
            codes = codes + a
            Equation.At(a, x, y)
          }
          case line if line.contains("from") => {
            val List(a, instr) = line.split(" is ").toList
            val List(delta, b) = instr.split(" from ").toList
            val List(dx, dy) = delta.split(",").map(_.toInt).toList
            codes = codes ++ Set(a, b)
            Equation.Delta(a, b, dx, dy)
          }
          case line if line.contains("between") => {
            val List(a, instr) = line.split(" is between ").toList
            val List(b, c) = instr.split(" and ").toList
            codes = codes ++ Set(a, b, c)
            Equation.Between(a, b, c)
          }
        }.toList
        (eqs, codes)
      }
      val (equations, codes) = parseAsEquation(in)
      val codeMap = codes.toIndexedSeq.zipWithIndex.toMap
      val A = DenseMatrix.zeros[Double](equations.length, codes.size)
      val B = DenseMatrix.zeros[Double](equations.length, 2) // 2 dims
      // Fill in system
      equations.zipWithIndex.foreach { case (eq, idx) =>
        eq match {
          case Equation.At(a, x, y) => { // a = c
            A(idx, codeMap(a)) = 1
            B(idx, 0) = x
            B(idx, 1) = y
          }
          case Equation.Delta(a, b, dx, dy) => { // a - b = d
            A(idx, codeMap(a)) = 1
            A(idx, codeMap(b)) = -1
            B(idx, 0) = dx
            B(idx, 1) = dy
          }
          case Equation.Between(a, b, c) => { // 2a -b -c = 0
            A(idx, codeMap(a)) += 2
            A(idx, codeMap(b)) -= 1
            A(idx, codeMap(c)) -= 1
          }
        }
      }
      val solution = pinv(A) * B
      val xPos = (solution(codeMap("X"), 0).round, solution(codeMap("X"), 1).round)
      println(s"X found at $xPos!")
    }
  }
}

@tailrec
def fill(nodes: Map[String, Node], searchingFor: String, it: Int = 0): Map[String, Node] = {
  var finished = false
  var nodeMap: Map[String, Node] = nodes
  var updates = 0
  for (i <- nodeMap.keys) {
    // Map identical nodes
    for (j <- nodeMap.keys) {
      if (i != j) {
        if (nodeMap(i).between.intersect(nodeMap(j).between).nonEmpty) {
          nodeMap = nodeMap.updated(i, nodeMap(i).copy(isSameAs = nodeMap(i).isSameAs + j, between = nodeMap(i).between ++ nodeMap(j).between))
          nodeMap = nodeMap.updated(j, nodeMap(j).copy(isSameAs = nodeMap(j).isSameAs + i, between = nodeMap(i).between ++ nodeMap(j).between))
          updates += 1
        }
        val keySetA = nodeMap(i).offset.keySet
        val keySetB = nodeMap(j).offset.keySet
        val sharedOffsets = keySetA.intersect(keySetB)
        if (sharedOffsets.nonEmpty && sharedOffsets.forall(o => nodeMap(i).offset(o) == nodeMap(j).offset(o))) {
          nodeMap = nodeMap.updated(i, nodeMap(i).copy(isSameAs = nodeMap(i).isSameAs + j, between = nodeMap(i).between ++ nodeMap(j).between))
          nodeMap = nodeMap.updated(j, nodeMap(j).copy(isSameAs = nodeMap(j).isSameAs + i, between = nodeMap(i).between ++ nodeMap(j).between))
          updates += 1
        }
      }
    }
    if (nodeMap(i).offset.nonEmpty) {
      nodeMap(i).offset.foreach { (code, offset) => {
        val (x, y) = offset
        val rel = nodeMap(code)
        if (rel.location.isDefined) {
          // If relative has location, we got our location
          nodeMap = nodeMap.updated(i, nodeMap(i).copy(location = Some((rel.location.get._1 + x, rel.location.get._2 + y))))
        } else {
          // If, on the other hand, it has other offsets, we can add the relative offsets to our own
          val otherOffsets = rel.offset.filterNot((c,_) => c == i)
          if (otherOffsets.nonEmpty) {
            val relativeOffsets = otherOffsets.map((code, otherOffset) => (code, (otherOffset._1 + offset._1, otherOffset._2 + offset._2)))
            nodeMap = nodeMap.updated(i, nodeMap(i).copy(offset = nodeMap(i).offset ++ relativeOffsets))
          }
        }
      }}
    }
    if (nodeMap(i).between.nonEmpty) {
      nodeMap(i).between.foreach { (a, b) => {
        (nodeMap.get(a), nodeMap.get(b)) match {
          case (Some(_, Some(otherA), _, _, _), Some(_, Some(otherB), _, _, _)) => {
            val (midX, midY) = findMidPoint(otherA, otherB)
            nodeMap = nodeMap.updated(i, nodeMap(i).copy(location = Some((midX, midY))))
            updates += 1
          }
          case _ => ()
        }
      }}
    }
    if (nodeMap(i).isSameAs.nonEmpty) {
      nodeMap(i).isSameAs.foreach(n => {
        val other = nodeMap(n)
        if (other.location.isDefined) {
          nodeMap = nodeMap.updated(i, nodeMap(i).copy(location = other.location))
          updates += 1
        }
      })
    }
//    println(s"$updates updates made")
//    nodeMap(i) match {
//      case Node(code, Some(location), _, _, _) => () // Do nothing
//      case Node(code, None, Some((otherCode, offset)), None, _) => {
//        nodeMap.get(otherCode) match {
//          case Some(Node(_, Some(otherLocation), _, _, _)) => {
//            nodeMap = nodeMap.updated(i, nodeMap(i).copy(location = Some((otherLocation._1 + offset._1, otherLocation._2 + offset._2))))
//          }
//          case _ => ()
//        }
//      }
//      case Node(code, None, _, Some((a, b)), _) => {
//        (nodeMap.get(a), nodeMap.get(b)) match {
//          case (Some(_, Some(otherA), _, _, _), Some(_, Some(otherB), _, _, _)) => {
//            val midX = (otherA._1 + otherB._1) / 2
//            val midY = (otherA._2 + otherB._2) / 2
//            nodeMap = nodeMap.updated(i, nodeMap(i).copy(location = Some((midX, midY))))
//          }
//          case _ => () // either one of the nodes doesn't exist, or doesn't have location defined
//        }
//      }
//      case _ => () // Do nothing if it's partially filled
//    }
    // Reimplemented as a simpler for loop with if circuit breakers for simplicity in part 2
  }
  print(".")
  // Continue until shovel is found
  if (nodeMap(searchingFor).location.isDefined) nodeMap
  else fill(nodeMap, searchingFor, it + 1)
}

def findMidPoint(a: (Int, Int), b: (Int, Int)): (Int, Int) = {
  val (ax, ay) = a
  val (bx, by) = b
  val dx = bx - ax
  val dy = by - ay
  (ax + dx/2, ay + dy/2)
}

def parse(in: String): Map[String, Node] = {
  val list = in.split('\n').flatMap {
    case line if line.contains("is at") => {
      val List(code, location) = line.split(" is at ").toList
      val List(x, y) = location.split(",").map(_.toInt).toList
      List(code -> Node(code, location = Some((x, y))))
    }
    case line if line.contains("from") => {
      val List(code, instr) = line.split(" is ").toList
      val List(location, otherCode) = instr.split(" from ").toList
      val List(x, y) = location.split(",").map(_.toInt).toList
      val isSame = x == 0 && y == 0
      List(
        code -> Node(code, offset = Map(otherCode -> (x, y)), isSameAs = if (isSame) { Set(otherCode) } else { Set() }),
        otherCode -> Node(otherCode, offset = Map(code -> (-x, -y)), isSameAs = if (isSame) { Set(code) } else { Set() }),
      )
    }
    case line if line.contains("between") => {
      val List(code, instr) = line.split(" is between ").toList
      val List(a, b) = instr.split(" and ").toList
      List(
        code -> Node(code, between = Set((a, b))),
        a -> Node(a), b -> Node(b)
      )
    }
//    case line => throw IllegalArgumentException(s"Can't parse instruction [$line]")
    case _ => List()
  }.toList
  merge(list)
}

def merge(list: List[(String, Node)]): Map[String, Node] = {
  var nodeMap: Map[String, Node] = Map()
  for (i <- list.indices) {
    val (code, node) = list(i)
    nodeMap.get(code) match {
      case None => nodeMap = nodeMap.updated(code, node)
      case Some(n) => {
        val merged = n.copy(
          location = if (node.location.isDefined) { node.location } else { n.location },
          offset = node.offset ++ n.offset,
          between = node.between ++ n.between,
          isSameAs = node.isSameAs ++ n.isSameAs,
        )
        nodeMap = nodeMap.updated(code, merged)
      }
    }
  }
  nodeMap
}