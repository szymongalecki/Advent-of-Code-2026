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

  println(s"Part 1: ${part1(parse("inputs/day_03"))}")

main()
