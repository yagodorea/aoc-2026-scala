package org.yago.advent

import scala.io.Source
import scala.util.Using
import scala.util.matching.Regex

@main
def dayEleven(): Unit = {
  val testInput = """acc = acc + 48 if acc < 460
                    |acc = 1538 - acc
                    |acc = 2109 - acc if acc > 1055
                    |acc = acc + 513
                    |acc = acc + -8 if acc > 1554
                    |acc = 3937 - acc
                    |acc = 4773 - acc if acc > 2385
                    |acc = acc + 1 if acc > 2380
                    |acc = 4765 - acc if acc < 2382
                    |acc = acc + -1 if acc < 2384
                    |acc = 4769 - acc if acc < 2385
                    |acc = acc + -359""".stripMargin
//  val testProgram = Program(testInput, 2026L) // should print 3545
//  println("Running on real input")
//  val realInput = Using(Source.fromFile("src/main/scala/day11input.txt"))(_.mkString).get
//  val realProgram = Program(realInput, 2026L)

//  val testProgram2 = Program(testInput, 2026L) // should print 2026
  val testProgram3 = Program(testInput, 2026L)
  val testIntervals = testProgram3.process()
  val testAnswer = testProgram3.getAnswer(testIntervals)
  println(s"Intervals: $testIntervals")
  println(s"Answer = ${testAnswer}")
  println("======= real input")
  val realInput = Using(Source.fromFile("src/main/scala/day11input.txt"))(_.mkString).get
  val realProgram = Program(realInput, 2026L)
  val realIntervals = realProgram.process()
  val realAnswer = realProgram.getAnswer(realIntervals)
//  println(s"Intervals: $realIntervals")
  println(s"Answer = ${realAnswer}")
}

case class Program(input: String, init: Long) {
  var acc = init
  var potentialIds: List[Long] = List(init)
  val addRegex: Regex = """acc = acc \+ (-?\d+).*""".r
  val subRegex: Regex = """acc = (-?\d+) - acc.*""".r
  val ifRegex: Regex = """if acc ([><]) (-?\d+)""".r

  val allRegex: Regex = """acc = (acc \+ (-?\d+)|(-?\d+) - acc).*""".r

  def parseCommand(line: String): Command = {
    val res = allRegex.findAllIn(line).toList.collectFirst {
      case addRegex(num) => (Op.ADD, num.toLong)
      case subRegex(num) => (Op.SUB, num.toLong)
    }
    if (res.isEmpty) throw IllegalArgumentException(s"Could not parse line $line")
    val condition = ifRegex.findAllIn(line).toList.collectFirst {
      case ifRegex(op, num) => Condition(Op(op), num.toLong)
    }
    val (cmd, arg) = res.get
    Command(cmd, arg, condition)
  }

  var commands = input.split("\n").map(parseCommand).toSeq
  optimize()
//  println(commands.mkString("\n"))
//  commands.reverse.foreach(_.apply())
//  println(s"Acc = $acc")
//  println(s"Potential results (${potentialIds.length}) => ${potentialIds.mkString(",")}")

  /**
   * Part 2 - Rather than taking an item number and returning its location ID, the logistics software
   * actually takes a location ID and returns the item number of the item stored there.
   * We have now to retur every location ID which produces the item number 2026.
   *
   * In the above example, there are exactly 40 location IDs which produce item number 2026:
   * 412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447,
   * 448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477,
   * 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507
   *
   * We can't simply apply the commands in the inverse order, because when there
   * is a conditional command, our solution space splits into 2:
   * Starting with acc = X
   * acc = X + 48 if acc < 460 => [(X if X>=460), (X+48 if X<460)]
   * acc = 1538 - acc => [(1538-X if X>=460), (1586-X if X<460)]
   * acc = 2109 - acc if acc > 1055 => [
   *  (1538-X if X>=460 and 1538-X<=1055),
   *  (2109-(1538-X) if X>=460 and 1538-X>1055),
   *  (1586-X if X<460 and 1586-X<=1055),
   *  (2109-(1586-X) if X<460 and 1586-X>1055),
   * ]
   * ... and so on
   * We need a new data model that can support:
   *      1. the accumulation of these operations
   *      2. the evaluation of conditions
   *
   */

//  /** This object can store an operation and be calculated lazily */
//  case class State(
//    internal: Option[State] = None,
//    offset: Long = 0,
//    sign: Int = 1,
//    upperBound: Long = Long.MaxValue,
//    lowerBound: Long = Long.MinValue,
//  ) {
//    /**
//     * val n = Variable() // N
//     * val n2 = Variable(100 - n) // acc = 100 - acc
//     * val n3 = Variable(n2 + 10, Condition(Op.GT, 500L)) // acc = acc + 10 if acc > 500
//     * val n4 = Variable(400 - n3, Condition(Op.LT, 800)) // acc = 400 - acc if acc < 800
//     *
//     * To resolve a value, one must go through the conditions, inside->out
//     * n range -> [-Inf, +Inf]
//     * n2 -> n, offset+=100, sign*=-1
//     * n3 -> [
//     *    n, range [-Inf, 500]
//     *    n, offset+=10, range [501, +Inf]
//     * ]
//     * n4 -> [
//     *    n, range [-Inf, 500] <- unchanged, <800 already satisfied by <=500
//     *    n, range [800, 500] <- pruned, can't be >=800 and <=500 at the same time
//     *    n, range [800, +Inf]
//     *    n, offset+=400, sign*=-1, range [501, 799]
//     * ]
//     * ... let's try
//     */
//
//    def invalidBounds(): Boolean = upperBound < lowerBound
//
//    /**
//     * Splits the boundaries, given a comparison operation, translating the condition coordinates
//     * first element is the matching, the other is the unmatching
//     */
//    def clamp(condition: Condition): (Option[State], Option[State]) = {
//      // A - X > B => X < A - B (threshold)
//      // A + X > B => X > B - A
//      val threshold = condition.num - offset
//      val (matchingBounds, notMatchingBounds) = {
//        (sign, condition.op) match {
//          case (1, Op.GT) =>
//            ((threshold + 1, Long.MaxValue),
//              (Long.MinValue, threshold))
//          case (1, Op.LT) =>
//            ((Long.MinValue, threshold - 1),
//              (threshold, Long.MaxValue))
//          case (-1, Op.GT) =>
//            ((Long.MinValue, -threshold - 1),
//              (-threshold, Long.MaxValue))
//          case (-1, Op.LT) =>
//            ((-threshold + 1, Long.MaxValue),
//              (Long.MinValue, -threshold))
//        }
//      }
//      def intersect(bounds: (Long, Long)): Option[State] = {
//        val lo = math.max(lowerBound, bounds._1)
//        val hi = math.min(upperBound, bounds._2)
//
//        Option.when(lo <= hi)(copy(lowerBound = lo, upperBound = hi))
//      }
//
//      (intersect(matchingBounds), intersect(notMatchingBounds))
//    }
//
//    def bounds() = s"[$lowerBound, $upperBound]"
//    def boundPlusOffset() = s"[${(sign*lowerBound)+offset}, ${(sign*upperBound)+offset}]"
//    def add(n: Long): State = copy(offset = offset + n)
//    /** n - variable */
//    def sub(n: Long): State = copy(offset = n - offset, sign = -sign)
//    def apply(cmd: Command): State = cmd.cmd match {
//      case Op.ADD => add(cmd.arg)
//      case Op.SUB => sub(cmd.arg)
//      case _ => this
//    }
//    override def toString(): String = {
//      sign match {
//        case -1L => s"$offset - N ${bounds()}"
//        case _ => s"$offset + N ${bounds()}"
//      }
//    }
//  }

  /**
   * Combinatorial explosion sucks, trying to use a different data model to process
   * the input backwards -> start from [2026,2026], and run backwards the command chain:
   * 1. If ADD X -> offset the interval by X
   * 2. If SUB FROM Y -> Reflect the interval around Y: [10, 12], sub from 8 -> [4, 6]
   * 3. Conditionals split the interval in two - one that applies the operation, one that doesn't
   * 4. Adjacent intervals can be merged
   */
  case class Interval(upper: Long, lower: Long) {
    def apply(cmd: Command): Interval = {
      cmd.cmd match {
        case Op.ADD => copy(upper = upper-cmd.arg, lower = lower-cmd.arg)
        case Op.SUB => copy(upper = cmd.arg-lower, lower = cmd.arg-upper)
        case _ => throw IllegalStateException("wrong command")
      }
    }
  }

  def intersect(a: Interval, b: Interval): Option[Interval] = {
    val lo = math.max(a.lower, b.lower)
    val hi = math.min(a.upper, b.upper)
    Option.when(lo <= hi)(Interval(hi, lo))
  }

  def merge(intervals: List[Interval]): List[Interval] = {
    intervals.sortBy(_.lower).foldLeft(List.empty[Interval]) {
      case (Nil, i) =>
        List(i)
      case (head :: tail, i) if i.lower <= head.upper + 1 =>
        head.copy(upper = math.max(head.upper, i.upper)) :: tail
      case (result, i) =>
        i :: result
    }.reverse
  }

  def conditionRange(condition: Condition): Interval =
    condition.op match {
      case Op.LT => Interval(condition.num - 1, Long.MinValue)
      case Op.GT => Interval(Long.MaxValue, condition.num + 1)
    }

  def oppositeRange(condition: Condition): Interval =
    condition.op match {
      case Op.LT => Interval(Long.MaxValue, condition.num)
      case Op.GT => Interval(condition.num, Long.MinValue)
    }

  def process(): List[Interval] = {
    println("Processing...")
    var intervals = List[Interval](Interval(lower = init, upper = init))
    commands.reverse.foreach { cmd =>
      intervals = merge(
        intervals.flatMap { interval =>
          cmd.condition match {
            case None => List(interval.apply(cmd))
            case Some(condition @ Condition(op, num)) => {
              val executed = interval.apply(cmd)
              val matching = intersect(executed, conditionRange(condition))
              val nonMatching = intersect(interval, oppositeRange(condition))

              matching.toList ++ nonMatching.toList
            }
          }
        }
      )
    }
    intervals
  }

  def getAnswer(intervals: List[Interval]): Long = {
    intervals.map(i => i.upper - i.lower + 1).sum
  }

  /**
   * Simply processing everything leads to combinatorial explosion, the input has
   * about 160 lines, so the potential state space is 2^160
   * This function optimizes the input command list by merging non-conditional operations
   */
  def optimize(): Unit = {
    println("Optimizing...")
    val result = scala.collection.mutable.ListBuffer.empty[Command]
    var sign = 1L
    var offset = 0L
    def flush(): Unit = {
      if (sign == 1)
        result += Command(Op.ADD, offset, None)
      else
        result += Command(Op.SUB, offset, None)
      sign = 1L
      offset = 0L
    }
    commands.foreach {
      case Command(cmd, arg, None) =>
        cmd match {
          case Op.ADD => offset += arg
          case Op.SUB =>
            sign = -sign
            offset = arg - offset
        }
      case conditional =>
        flush()
        result += conditional
    }
    flush()
    commands = result.toSeq
    println("Done.")
  }

//  def solutions(states: List[State], target: Long): List[Long] = {
//    states.flatMap { state =>
//      val x = state.sign * (target - state.offset)
//      if (x >= state.lowerBound && x <= state.upperBound)
//        Some(x)
//      else
//        None
//    }
//  }

  case class Command(cmd: Op, arg: Long, condition: Option[Condition]) {
    override def toString(): String = {
      val ifS = if (condition.isEmpty) { "" } else { s"if $acc ${condition.get.op} ${condition.get.num}" }
      s"$arg $cmd $acc $ifS"
    }

    private def applyOp(): Unit =
      cmd match {
        case Op.ADD => acc = arg + acc
        case Op.SUB => acc = arg - acc
        case _ => throw IllegalStateException("invalid operation")
      }

    def apply(): Unit = {
      val calc = toString
      condition match {
        case Some(Condition(op, num)) => {
          op match {
            case Op.GT if acc > num => applyOp()
            case Op.LT if acc < num => applyOp()
            case _ => ()
          }
        }
        case None => applyOp()
      }
      println(s"$calc == $acc")
    }
  }

  case class Condition(op: Op, num: Long)

  case class Op(op: String) {
    override def toString = op
    def inv(): Op = op match {
      case "-" => Op.ADD
      case "+" => Op.SUB
      case ">" => Op.LT
      case "<" => Op.GT
    }
  }
  object Op {
    val GT = Op(">")
    val LT = Op("<")
    val SUB = Op("-")
    val ADD = Op("+")
  }
}
