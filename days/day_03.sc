//> using scala 3
//> using toolkit default

import scala.annotation.tailrec

def parse(filepath: String): Vector[Vector[Char]] =
  val path = os.Path(filepath, base = os.pwd)
  if !os.exists(path) then
    println(s"file not found: $path")
    Vector.empty
  else os.read.lines(path).map(_.toVector).toVector

def part1(forrest: Vector[Vector[Char]]): Int =
  val side = math.min(forrest.length - 1, forrest(0).length - 1)
  val trees = forrest
    .zipWithIndex
    .flatMap((row, y) => row.zipWithIndex.map((c, x) => (y, x, c)))
    .filter((y, x, c) => c == '#')
    .map((y, x, c) => (y, x))
  val treeSet = trees.toSet

  @tailrec
  def square(y: Int, x: Int, side: Int, count: Int): Int =
    if side == 0 then count
    else if (
        treeSet.contains((y, x + side)) && treeSet.contains((y + side, x + side)) &&
        treeSet.contains((y + side, x))
      )
    then square(y, x, side - 1, count + 1)
    else square(y, x, side - 1, count)

  trees.map((y, x) => square(y, x, side, 0)).sum

def part2(forrest: Vector[Vector[Char]]): Int =
  val trees = forrest
    .zipWithIndex
    .flatMap((row, y) => row.zipWithIndex.map((c, x) => (y, x, c)))
    .filter((y, x, c) => c == '#')
    .map((y, x, c) => (y, x))
  val treeSet = trees.toSet

  def square(y1: Int, x1: Int, y2: Int, x2: Int): Boolean =
    val dy = y2 - y1
    val dx = x2 - x1
    if dx <= 0 then false
    else treeSet.contains((y1 + dx, x1 - dy)) && treeSet.contains((y2 + dx, x2 - dy))

  trees
    .combinations(2)
    .count {
      case Vector((y1, x1), (y2, x2)) => square(y1, x1, y2, x2)
      case _                          => false
    }

def test(result: Int, expected: Int): Unit =
  assert(result == expected, s"Expected $expected, but got $result")

def main(): Unit =
  test(part1(parse("tests/day_03_01_01")), 1)
  test(part1(parse("tests/day_03_01_02")), 1)
  test(part1(parse("tests/day_03_01_03")), 1)
  test(part1(parse("tests/day_03_01_04")), 1)
  test(part1(parse("tests/day_03_01_05")), 2)
  test(part1(parse("tests/day_03_01_06")), 2)
  test(part1(parse("tests/day_03_01_07")), 2)
  test(part1(parse("tests/day_03_01_08")), 2)
  test(part1(parse("tests/day_03_01_09")), 5)
  test(part1(parse("tests/day_03_01_10")), 30)

  test(part2(parse("tests/day_03_02_01")), 1)
  test(part2(parse("tests/day_03_02_02")), 1)
  test(part2(parse("tests/day_03_02_03")), 1)
  test(part2(parse("tests/day_03_02_04")), 1)
  test(part2(parse("tests/day_03_02_05")), 6)
  test(part2(parse("tests/day_03_02_06")), 6)
  test(part2(parse("tests/day_03_02_07")), 5)
  test(part2(parse("tests/day_03_02_08")), 196)

  println(s"Part 1: ${part1(parse("inputs/day_03"))}")
  println(s"Part 2: ${part2(parse("inputs/day_03"))}")

main()
