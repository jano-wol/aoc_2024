import Lake
open Lake DSL

require "leanprover-community" / "batteries" @ git "main"

package aoc {}

lean_lib Aoc {}

@[default_target]
lean_exe day01 { root := `Aoc.Day01 }
@[default_target]
lean_exe day02 { root := `Aoc.Day02 }
@[default_target]
lean_exe day03 { root := `Aoc.Day03 }
@[default_target]
lean_exe day04 { root := `Aoc.Day04 }
@[default_target]
lean_exe day05 { root := `Aoc.Day05 }
@[default_target]
lean_exe day06 { root := `Aoc.Day06 }
@[default_target]
lean_exe day07 { root := `Aoc.Day07 }
@[default_target]
lean_exe day08 { root := `Aoc.Day08 }
@[default_target]
lean_exe day09 { root := `Aoc.Day09 }
@[default_target]
lean_exe day10 { root := `Aoc.Day10 }
@[default_target]
lean_exe day11 { root := `Aoc.Day11 }
@[default_target]
lean_exe day12 { root := `Aoc.Day12 }
@[default_target]
lean_exe day13 { root := `Aoc.Day13 }
@[default_target]
lean_exe day14 { root := `Aoc.Day14 }
@[default_target]
lean_exe day15 { root := `Aoc.Day15 }
@[default_target]
lean_exe day16 { root := `Aoc.Day16 }
@[default_target]
lean_exe day17 { root := `Aoc.Day17 }
@[default_target]
lean_exe day18 { root := `Aoc.Day18 }
@[default_target]
lean_exe day19 { root := `Aoc.Day19 }
@[default_target]
lean_exe day20 { root := `Aoc.Day20 }
@[default_target]
lean_exe day21 { root := `Aoc.Day21 }
@[default_target]
lean_exe day22 { root := `Aoc.Day22 }
@[default_target]
lean_exe day23 { root := `Aoc.Day23 }
@[default_target]
lean_exe day24 { root := `Aoc.Day24 }
@[default_target]
lean_exe day25 { root := `Aoc.Day25 }
