package org.yago.advent

import scala.annotation.tailrec

case class Password(seed: String, start: Int, length: Int)

val day8test = (Password("abcde", 60, 8) -> "dceacbed")

@main
def dayEight(): Unit = {
  // Part 1
  val testDecoder = Decoder(day8test._1)
  val answer = testDecoder.decode()
  assert(answer == day8test._2, s"Expected ${day8test._2}, got $answer")
  println("Tests pass, running on real input")

  val realInput = Password("kjfvqbtp", 1506, 16)
  val decoder = Decoder(realInput)
  val pass = decoder.decode()
  println(s"[Part 1] Password = $pass")
  println(s"Boundaries of 7 -> ${decoder.getChunkBoundaries(7)}")
  println(s"Boundaries of 8 -> ${decoder.getChunkBoundaries(8)}")
  decoder.memoize(8)
  val chunk35 = decoder.getChunkN(35)
  assert(chunk35 == "bqvkptfjqvftbqvkkfjqvftbqpkfjqvfttp", s"Got wrong value for chunk 35 in improved solver -> $chunk35")

  val test2 = testDecoder.decodeImproved()
  assert(test2 == "edebcaac", s"Expected edebcaac for the improved decoder, got $test2")

  val pass2 = decoder.decodeImproved()
  println(s"[Part 2] Improved decoder password = $pass2")

}

case class Decoder(password: Password) {
  private var buffer = ""
  private var memo: Map[Int, String] = Map()
  private var realStart = -1L

  /**
   * The amount of buffer extensions we need to make is calculable - it's simply the sum of i, starting
   * on 1, until we pass password.start + password.length, so if we can calculate this , we know the number
   * of iterations we have to make, then it's just a for-loop
   *
   * The sum of k positive integers = k(k+1)/2, which needs to be >= N
   * k^2 + k -2N >= 0 // ∆ = b^2 - 4ac = 1^2 - 4(1)(-2N) = 1 + 8N
   * k = (-b +- sqrt(∆))/2a
   * k = (-1 + sqrt(1 + 8N))/2 <-- this is what we need to calculate
   */
  def decode(): String = {
    buffer = password.seed
    val N = password.start + password.length
    val k = Math.ceil((-1.0 + Math.sqrt(1 + 8 * N))/2.0).toInt
    println(s"Running extension $k times for $password")
    for (i <- 1 to k) {
      val pick = buffer.substring(i-1, i+i-1)
//      println(s"[$i] \t-> ${pick.reverse} (index ${buffer.length+1} on the buffer) \t (${buffer.length + 1} + ${pick.length} < ${password.start} + ${password.length})")
      buffer = buffer + pick.reverse
    }
    buffer.substring(password.start - 1, password.start - 1 + password.length)
  }


  /**
   * For part 2, we need to add 100000000000000 (100 trillion) to the password start
   * Our for-loop would now have run more than 14 million times (14142136)
   * The best course of action would probably be to find a way to calculate the password
   * instead of generate it. That's what the problem is affirming
   * Given a specific seed, what do the passwords look like for each iteration, in relation
   * to the seed and the length?
   *
   * Debugging.......
   * bqvkptfjqvftbqvkkfjqvftbqpkfjqvfttp -> chunk 35 comes from buffer[35 to 70]
   * We can determine the boundaries of any chunk. Chunk 35's boundaries are [604 to 35]
   * If we can calculate the chunk number[s], we can backtrack to the compounding chunks that generate it
   * Chunk 35 -> (35-70) -> Chunks 7 through 11         ->  vqjfk[pt tfvqjfkp qbtfvqjfk kvqbtfvqjf tpkvqb]tfvqj -> inv -> bqvkptfjqvftbqvkkfjqvftbqpkfjqvfttp
   * Chunk 11 -> (11-22) -> Chunks 2 through 5          ->  f[j qvf tbqv kpt]bq -> inv -> tpkvqbtfvqj
   * Chunk 10 -> (10-20) -> Chunks 2 through 5          ->  [fj qvf tbqv k]ptbq -> inv -> kvqbtfvqjf
   * Chunk 9  -> (9-18)  -> Chunks 1 through 4          ->  [k fj qvf tbq]v -> inv -> qbtfvqjfk
   * (8 and below needs the seed directly)
   * Chunk 8  -> (8-16)  -> seed + Chunks 1 through 4   ->  kjfvqbt[p k fj qvf t]bqv -> inv -> tfvqjfkp
   * Chunk 7  -> (7-14)  -> seed + Chunks 1, 2 and 3    ->  kjfvqb[tp k fj qv]f -> inv -> vqjfkpt
   *
   * Solution -> given position N:
   *    1. Memoize first X chunks <- cheap to generate
   *    2. find the chunk K that N is located at (getChunkFromPosition)
   *    3. find all the chunks C that compose chunk K (getChunkBoundaries)
   *    4. repeat step 3 for each chunk of C, recursively, until the chunks are in our memo
   */
  def decodeImproved(): String = {
    // Memoize first 40 chunks
    memoize(40)
    realStart = password.start + 100_000_000_000_000L
    val chunksContainingPass = List(
      getChunkFromPosition(realStart),
      getChunkFromPosition(realStart + password.length)
    ).distinct
    println(s"Chunks containing password = $chunksContainingPass")
    val chunks = chunksContainingPass.map(getChunkN).mkString("")
    val index = getPasswordRealIndex(chunks, chunksContainingPass.head)
    chunks.substring(index, index + password.length)
  }

  def memoize(n: Int): Unit = {
    buffer = password.seed
    for (i <- 1 to n) {
      val pick = buffer.substring(i - 1, i + i - 1)
      memo = memo + (i -> pick.reverse)
      buffer = buffer + pick.reverse
    }
  }

  def getChunkN(n: Long): String = {
    if (memo.contains(n.toInt)) return memo(n.toInt)
    val composingChunks = getComposingChunks(n)
//    println(s"Chunk $n is composed from chunks ${composingChunks.mkString(",")}")
    val chunks = composingChunks.map(getChunkN).mkString("")
    val (start, _) = getChunkBoundaries(composingChunks.head)
    val (_, end) = getChunkBoundaries(composingChunks.last)
    chunks.substring((n - start).toInt, (2L * n - start).toInt).reverse // TODO: some substring of this
  }

  def getPasswordRealIndex(chunk: String, chunkNumber: Long): Int = {
    // Password start is contained in chunk
    // We know the index of the chunk based on chunkNumber (eg.: chunk 35 of the realInput starts on
    // index 603 of the buffer, zero-indexed, or 604 if 1-indexed)
    // For the first example this function should return 9
    // chunk = acbedeaccdceacbedeacc, answer = dceacbed, chunkNumber = 10
    // getChunkBoundaries(10) = (51, 61), password.start = 60, so start = password.start - boundaries._1
    val (start, _) = getChunkBoundaries(chunkNumber)
    (realStart - start).toInt
  }

  /** Find all chunks that compose chunk c */
  private def getComposingChunks(c: Long): List[Long] = {
    val start = getChunkFromPosition(c)
    val end = getChunkFromPosition(c + c)
    (start to end).toList
  }

  /**
   * Returns the specific chunk where a position is located. 0 for inside the seed, using
   * the k = (-1 + sqrt(1 + 8N))/2 equation calculated above
   */
  private def getChunkFromPosition(pos: Long): Long = {
    if (pos < password.seed.length) 0L
    else invertedSum(pos - password.seed.length)
  }

  /**
   * Returns boundaries of chunk n
   */
  def getChunkBoundaries(n: Long): (Long, Long) = {
    val lowerBound = getSum(n-1) + password.seed.length
    val upperBound = lowerBound + n
    (lowerBound+1L, upperBound+1L)
  }

  private def getSum(n: Long): Long = n * (n + 1) / 2L

  private def invertedSum(k: Long): Long = Math.ceil((-1.0 + Math.sqrt(8 * k))/2.0).toLong
}
