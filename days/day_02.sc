//> using scala 3
//> using toolkit default

import scala.annotation.tailrec

def parse(filepath: String): Vector[Char] =
  val path = os.Path(filepath, base = os.pwd)
  if !os.exists(path) then
    println(s"file not found: $path")
    Vector.empty
  else os.read(path).trim.toVector

def colorPosition(c: Char): Int = c match
  case 'r' => 0
  case 'o' => 1
  case 'y' => 2
  case 'g' => 3
  case 'b' => 4
  case 'v' => 5

def calculateDistance(from: Char, to: Char): Int =
  (colorPosition(to) - colorPosition(from) + 5) % 6 + 1

def test(result: Int, expected: Int): Unit =
  assert(result == expected, s"Expected $expected, but got $result")

def part1(instruction: Vector[Char]): Int =

  @tailrec
  def inner(instruction: Vector[Char], start: Char, distance: Int): Int =
    instruction match
      case head +: tail =>
        inner(tail, head, distance + calculateDistance(from = start, to = head))
      case _ => distance

  inner(instruction, 'r', 0)

def part2(instruction: Vector[Char]): Int =

  @tailrec
  def inner(
      instruction: Vector[Char],
      newInstruction: Vector[Char],
      start: Char
  ): Vector[Char] =
    if instruction.isEmpty then newInstruction
    else
      val v = instruction.sortBy(end => -calculateDistance(from = start, to = end))
      inner(v.tail, newInstruction :+ v.head, v.head)
  part1(inner(instruction, Vector(), 'r'))

def main(): Unit =
  test(part1(parse("tests/day_02_01_01")), 11)
  test(part1(parse("tests/day_02_01_02")), 30)
  test(part1(parse("tests/day_02_01_03")), 35)

  test(part2(parse("tests/day_02_02_01")), 32)
  test(part2(parse("tests/day_02_02_02")), 33)
  test(part2(parse("tests/day_02_02_03")), 55)
  test(part2(parse("tests/day_02_02_04")), 103)

  println(s"Part 1: ${part1(parse("inputs/day_02"))}")
  println(s"Part 2: ${part2(parse("inputs/day_02"))}")

main()
