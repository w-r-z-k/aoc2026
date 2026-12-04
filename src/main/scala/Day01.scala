object Day01:
  /** Product of the three most common IDs. */
  def part1(lines: Vector[String]): Long =
    productOfFirstThree(lines)(count => -count)

  /** Product of the three least common IDs. */
  def part2(lines: Vector[String]): Long =
    productOfFirstThree(lines)(count => count)

  /** Sorts the IDs by rank(count), ascending, and multiplies the first three. */
  private def productOfFirstThree(lines: Vector[String])(rank: Int => Int): Long =
    lines
      .map(_.trim)                          // strip whitespace from both ends of each line
      .filter(_.nonEmpty)                   // remove blank lines
      .map(_.toLong)                        // convert each line to a Long
      .groupMapReduce(identity)(_ => 1)(_ + _) // Map: ID -> number of occurrences
      .toVector                             // (ID, count) pairs, which can be sorted
      .sortBy((_, count) => rank(count))    // order chosen by the caller
      .take(3)                              // keep the first three
      .map((id, _) => id)                   // drop the counts
      .product                              // multiply the IDs

/** Run with: sbt "run 1"  (add "example" to use the example file) */
@main def run(day: Int, rest: String*): Unit =
  val example = rest.contains("example")
  day match
    case 1 =>
      val lines = readLines(1, example)
      println(s"part 1: ${Day01.part1(lines)}")
      println(s"part 2: ${Day01.part2(lines)}")
    case _ => println(s"day $day not implemented")
