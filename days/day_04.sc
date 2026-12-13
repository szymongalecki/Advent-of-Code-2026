//> using scala 3
//> using toolkit default

import scala.annotation.tailrec

def parse(filepath: String): Vector[Vector[Char]] =
  val path = os.Path(filepath, base = os.pwd)
  if !os.exists(path) then
    println(s"file not found: $path")
    Vector.empty
  else os.read.lines(path).map(_.toVector).toVector

def compatible(v1: Vector[Char], v2: Vector[Char]): Boolean = v1
  .lazyZip(v2)
  .forall {
    case (c1, c2) if c1 != c2 && c1 != '?' && c2 != '?' => false
    case _                                              => true
  }

def instruction(v: Vector[Char], k: Int): Boolean = v
  .grouped(k)
  .toVector
  .combinations(2)
  .forall {
    case Vector(v1, v2) if compatible(v1, v2) => true
    case _                                    => false
  }

@tailrec
def length(v: Vector[Char], k: Int): Int =
  if instruction(v, k) then k else length(v, k + 1)

def part1(vs: Vector[Vector[Char]]): Int = vs.map(v => length(v, 1)).sum

def part2(vs: Vector[Vector[Char]]): Int = length(vs.flatten, 1)

def test(result: Int, expected: Int): Unit =
  assert(result == expected, s"Expected $expected, but got $result")

def main(): Unit =
  test(part1(parse("tests/day_04_01")), 16)
  test(part2(parse("tests/day_04_02")), 16)

  println(s"Part 1: ${part1(parse("inputs/day_04"))}")
  println(s"Part 2: ${part2(parse("inputs/day_04"))}")

main()
