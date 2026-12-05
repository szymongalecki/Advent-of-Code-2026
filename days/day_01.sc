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

def test(result: Int, expected: Int): Unit =
  assert(result == expected, s"Expected $expected, but got $result")

def part1(input: Vector[Int]) = solve(input, true)
def part2(input: Vector[Int]) = solve(input, false)

def main(): Unit =
  test(part1(parse("tests/day_01")), 186276)
  test(part2(parse("tests/day_01")), 193050)

  println(s"Part 1: ${part1(parse("inputs/day_01"))}")
  println(s"Part 2: ${part2(parse("inputs/day_01"))}")

main()
