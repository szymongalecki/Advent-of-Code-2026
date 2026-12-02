//> using scala 3
//> using toolkit default

def parse(filepath: String): Vector[Int] =
  val path = os.Path(filepath, base = os.pwd)
  if !os.exists(path) then
    println(s"file not found: $path")
    Vector.empty
  else os.read.lines(path).map(_.trim.toInt).toVector

def solve(input: Vector[Int], mostCommon: Boolean): Int =
  val sign = if mostCommon then -1 else 1
  input
    .groupBy(identity)
    .toVector
    .sortBy((n, occurences) => sign * occurences.size)
    .take(3)
    .map((n, _) => n)
    .product

def part1(input: Vector[Int]) = solve(input, true)
def part2(input: Vector[Int]) = solve(input, false)

@main def main(): Unit =

  val part1Test = part1(parse("tests/day_01.test"))
  val part1TestExpected = 186276
  assert(
    part1Test == part1TestExpected,
    s"Expected $part1TestExpected, but got $part1Test"
  )

  val part1Task = part1(parse("inputs/day_01.input"))
  val part1TaskExpected = 59343240
  assert(
    part1Task == part1TaskExpected,
    s"Expected $part1TaskExpected, but got $part1Task"
  )

  val part2Test = part2(parse("tests/day_01.test"))
  val part2TestExpected = 193050
  assert(
    part2Test == part2TestExpected,
    s"Expected $part2TestExpected, but got $part2Test"
  )

  val part2Task = part2(parse("inputs/day_01.input"))
  val part2TaskExpected = 305154080
  assert(
    part2Task == part2TaskExpected,
    s"Expected $part2TaskExpected, but got $part2Task"
  )
