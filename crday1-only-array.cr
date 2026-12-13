# AoC 2026 day1

alias Pair = Tuple(Int64,Int32)
alias Assocs = Array(Pair)

# it's really ugly compare to haskell code of the same function.
# Creates a new Array(Pair), insert `pair' in the Array `assocs'
# by frequency.
def insert(assocs : Assocs, pair : Pair) : Assocs
  _, freq = pair
  place = assocs.index { |(_, val)| freq <= val }
  if place
    if freq == assocs[place][1]
      assocs[0..place].push(pair) + assocs[place+1..]
    else # negative index count from the end, not a great idea.
      if place == 0
        assocs.clone.unshift(pair)
      else
        assocs[0..place-1].push(pair) + assocs[place..]
      end
    end
  else
    assocs.clone.push pair
  end
end

# Compare to haskell code it's ugly.
# Builds An Array of Pair from the Array(Int64).
# A pair consists of an Int64 and its frequency in the initial Array.
def build_assocs(ints : Array(Int64)) : Assocs
  ints.reduce(Assocs.new) do |assocs, n|
    place = assocs.index { |(key, _)| key == n }
    if place
      key, val = assocs[place]
      assocs[place] = {key, (val+1)}
    else
      assocs.push({n, 1})
    end
    assocs
  end
end

# Reads data from `filename'.
# Returns an Assocs.
def read_datas(filename : String) : Assocs
  ints = File.read_lines(filename, chomp: true).map do |str|
    str.to_i64
  end
  build_assocs(ints)
end

# Keeps the first value of each element of an Assocs
def keys(assocs : Assocs) : Array(Int64)
  assocs.map { |(key, _)| key }
end

# Contructs the Tuple of solution to part1 and part2.
def solve(assocs : Assocs) : Tuple(Int64, Int64)
  # sort the first 3 element of assocs.
  start = assocs[0..2].reduce(Assocs.new) do |acc, pair|
    insert acc, pair
  end

  # builds two sorted array of 3 elements by frequency, the first is with the
  # the least frequent elements, the second, with the most frequent
  # elements.
  bottom, top = assocs[3..].reduce({start, start}) do |(bots, tops), (n, f)|
    b = bots[2][1]
    t = tops[0][1]
    if f < b
      {insert(bots[0..1], {n, f}), tops}
    elsif f > t
      {bots, insert(tops[1..2], {n, f})}
    else
      {bots, tops}
    end
  end
  {keys(bottom).product, keys(top).product}
end

def main()
  assocs = read_datas("day1.txt")
  bot, top = solve(assocs)
  print "Part1: #{top}\n"
  print "Part2: #{bot}\n"
end

main
