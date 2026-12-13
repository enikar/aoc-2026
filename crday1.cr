# AoC 2026 day1

# Reads integers from the file `filename', et builds an Array(Int64)
# sorted by frequency.
def read_datas(filename : String) : Array(Int64)
  ints = File.read_lines(filename, chomp: true).map do |str|
    str.to_i64
  end
  assocs = ints.tally.to_a.sort { |fst, snd| fst[1] <=> snd[1] }
  assocs.map {|(key, _)| key }
end

# Computes the product of the thre first elements
# from an Array(Int64)
def partx(ints : Array(Int64)) : Int64
  ints[0..2].reduce(1_i64) do |acc, val|
    acc * val
  end

end

def main()
  ints = read_datas("day1.txt")
  print "Part1: #{partx(ints.reverse)}\n"
  print "Part2: #{partx(ints)}\n"
end

main
