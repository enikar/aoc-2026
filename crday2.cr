# AoC 2026 day2

# It's my first try in crystal.

# Add to_a to the String class. This way we can
# use an Array(Char) rather than a String.
# It should be better to include Enumerable and
# define #each as an alias of #each_char, but that
# doesn't work as in ruby.
# But this is useless, we have to use String#chars which returns
# an Array(Char) as required.
# Finally, I understood how to make String an Enumerable:
# class String
#   include Enumerable(self)
#   def each(&)
#     each_chars do |c|
#       yield c
#     end
#   end
# end


MOTIF = "roygbv"

# Terminates the program nicely
def die(message : String) : NoReturn
  STDERR.puts message
  exit 1
end

# rolls the motif by `step' to the left.
def roll_motif(motif : Array(Char), step : Int32) : Array(Char)
  return motif if step.zero?

  motif[step..motif.size-1] + motif[0..step-1]
end

# It should be possible to define next instruction as an iterator.
# It'd simplify part2.
# Yields the next instruction and the crossed distance in the motif.
def next_instruction(prog : Hash(Char, Int32), motif : Array(Char)) : Tuple(Int32,Char)
  lg = motif.size
  rg = (1..lg).to_a.reverse
  pat = motif[1..].reverse.unshift(motif[0])
  pair = rg.zip(pat).each do |(n, instr)|
    break {n, instr} if prog.has_key?(instr)
  end
  die("next_instruction: no instruction found.") if pair.nil?
  pair
end

def part2(program : Array(Char)) : Int32
  motif = MOTIF.chars
  prog = program.tally
  distance = 0
  until prog.empty?
    d, instr = next_instruction(prog, motif)
    # cnt = prog.delete instr # should work but it doesn't.
    cnt = prog[instr]
    prog.delete instr
    distance += d + (cnt-1) * motif.size
    motif = roll_motif(motif, d)
  end
  distance
end

def part1(program : Array(Char)) : Int32
  motif = MOTIF.chars
  program.reduce(0) do |acc, instr|
    n = motif.index instr
    die("part1: can't find index of #{instr}") if n.nil?
    motif = roll_motif(motif, n)
    acc + (n.zero? ? motif.size : n)
  end
end

program = File.read("day2.txt").chomp.chars
puts "Part1: #{part1(program)}"
puts "Part2: #{part2(program)}"
