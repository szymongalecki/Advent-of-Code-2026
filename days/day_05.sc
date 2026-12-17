//> using scala 3
//> using toolkit default

import scala.annotation.tailrec

def parse(filepath: String): Vector[String] =
  val path = os.Path(filepath, base = os.pwd)
  if !os.exists(path) then
    println(s"file not found: $path")
    Vector.empty
  else os.read(path).split(" ").toVector

@tailrec
def evaluate(sequence: Vector[String], acc: Int): Int =
  val button = """\[(\d+)?(\*|oct|bksp|->|/)?(\d+)?\]""".r
  sequence match
    case button(null, "*", a) +: tail => evaluate(tail, a.toInt * acc)
    case button(null, "/", a) +: tail => evaluate(tail, acc / a.toInt)
    case button(a, "->", b) +: tail   =>
      evaluate(tail, acc.toString.replace(a.toString, b.toString).toInt)
    case button(null, "oct", null) +: tail  => evaluate(tail, acc.toOctalString.toInt)
    case button(null, "bksp", null) +: tail => evaluate(tail, acc / 10)
    case button(a, null, null) +: tail      =>
      evaluate(tail, if acc == 0 then a.toInt else (acc.toString + a.toString).toInt)
    case _ => acc

def test(result: Int, expected: Int): Unit =
  assert(result == expected, s"Expected $expected, but got $result")

def part1(buttons: Vector[String]) = (1 to 3)
  .flatMap(n => Vector.fill(n)(buttons).flatten.combinations(n).flatMap(_.permutations))
  .map(s => evaluate(s, 0))
  .toSet
  .sum

test(part1(parse("tests/day_05")), 4268)
println(s"Part 1: ${part1(parse("inputs/day_05"))}")
