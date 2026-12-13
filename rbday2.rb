# AoC 2026 day 2

# frozen-string-literal: true

# Honestly, now I prefer coding in haskell.
# It is more handy.

# Maybe make a class to hold a Finit type which rolls
# within a fixed set of values, like modular arithmetic.

# Make String an Enumerable
# This way we can use to_a and all methods from Enumerable.
class String
  include Enumerable
  alias each each_char
end

MOTIF = 'roygbv'

def roll_motif(motif, step)
  return motif if step.zero?

  motif[step..motif.size - 1] + motif[0..step - 1]
end

def next_instruction(prog, motif)
  lg = motif.size
  rg = (1..lg).to_a.reverse
  pat = motif[1..].reverse.unshift(motif[0])
  rg.zip(pat).each do |pair|
    break pair if prog.include?(pair[1])
  end
end

def reduce_prog(program, instr)
  if program[instr] == 1
    program.delete(instr)
  else
    program[instr] -= 1
  end
end

# we can do better. There is no need to loop so many times.
# The job can be compute is at most 6 loop.
def part2a(program)
  motif = MOTIF.to_a
  prog = program.tally
  distance = 0
  until prog.empty?
    d, instr = next_instruction(prog, motif)
    distance += d
    reduce_prog(prog, instr)
    motif = roll_motif(motif, d)
  end
  distance
end

# Well, there is no difference in the execution time.
def part2b(program)
  motif = MOTIF.to_a
  prog = program.tally
  distance = 0
  until prog.empty?
    d, instr = next_instruction(prog, motif)
    cnt = prog.delete instr
    distance += d + (cnt - 1) * motif.size
    motif = roll_motif(motif, d)
  end
  distance
end

def part1(program)
  motif = MOTIF.to_a
  program.reduce(0) do |acc, instr|
    n = motif.index instr
    motif = roll_motif(motif, n)
    acc + (n.zero? ? motif.size : n)
  end
end

program = IO.read('day2.txt').chomp
print "Part1: #{part1(program)}\n"
print "Part2: #{part2b(program)}\n"
