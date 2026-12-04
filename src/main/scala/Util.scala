import scala.io.Source
import scala.util.Using

/** Reads inputs/dayNN.txt (real input) or inputs/dayNN.example.txt. */
def readInput(day: Int, example: Boolean = false): String =
  val suffix = if example then ".example" else ""
  val path = f"inputs/day$day%02d$suffix.txt"
  Using.resource(Source.fromFile(path))(_.mkString).stripTrailing()

def readLines(day: Int, example: Boolean = false): Vector[String] =
  readInput(day, example).linesIterator.toVector
