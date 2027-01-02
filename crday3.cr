# AoC 2026 day3

class Hash
  # Maybe it's possible to make it simpler.
  # We adapt the code of Hash#reject(& : K, V ->) : Hash(K,V)
  # Returns a new hash.
  # Drops all elements from a hash while the block returns
  # true. The block argument is the key of an element.
  def drop_while(& : K ->) : Hash(K, V)
    h = {} of K => V
    h.compare_by_identity if compare_by_identity?
    drop = true
    each_with_object(h) do |(k, v), acc|
      drop = yield(k) if drop
      acc[k] = v unless drop
    end
  end
end

class Array
  def drop_while(& : T ->) : Array(T)
    arr = [] of T
    drop = true
    each do |e|
      drop = yield(e) if drop
      arr << e unless drop
    end
    arr
  end
end

alias Board = Hash(Int32, Array(Int32))

# Reads the board from filename.
# We use a sparse representation of the board.
# A Hash maps line numbers to an Array of columns number of # character.
def read_board(filename : String) : Board
  lines = File.read_lines(filename, chomp: true)
  h = Board.new(initial_capacity: 141)
  lines.each_with_index do |str, y|
    columns = str.chars.zip(0..).select do |(c, x)|
      c == '#'
    end
    h[y] = columns.map { |c, x| x }
  end
  h
end

# Counts squares which sides are in a line or a column.
# Well, three nested reduce is not very nice.
def part1(board : Board) : Int32
  board.reduce(0) do |acc, (y0, xs)|
    acc + xs.reduce(0) do |acc, x0|
      acc + xs.drop_while { |x| x <= x0 }.reduce(0) do |acc, x|
        y = y0 + (x - x0)
        if board.has_key?(y)
          line = board[y]
          if line.index(x0) && line.index(x)
            acc + 1
          else
            acc
          end
        else
          acc
        end
      end
    end
  end
end

# Vector class represents 2 dimensional vectors.
class Vector
  getter :x, :y

  def initialize(@x : Int32, @y : Int32)
  end

  # Computes the vector perpendicular to self with the same
  # magnitude, counter clock wise.
  def perp : Vector
    Vector.new(-@y, @x)
  end

  # Computes vector from self to other
  def vec(other : Vector) : Vector
    Vector.new(other.x - @x, other.y - @y)
  end

  # Translates self by other.
  # Here self Vector is viewed as a point.
  def translate(other : Vector) : Vector
    Vector.new(@x + other.x, @y + other.y)
  end

  # Checks if self is in the board.
  # Well, types in crystal are not very nice
  # nil is falsey, false is falsey but other values
  # are true, then between, #has_key? which yields
  # true or nil, and #index which returns nil or
  # an Int32, we must provide the an union of the three
  # types.
  def on_board?(board : Board) : Bool | Int32 | Nil
    board.has_key?(@y) && board[@y].index(@x)
  end

  def to_s(io : IO)
    io << "Vector<x="
    io << @x
    io << "y="
    io << @y
    io << ">"
  end
end

# Counts squares which sides are not in a line or in a column.
# it works fine slower than haskell code… the code is not really the
# same, in haskell I use list monad, not foldl.
# this time I used four nested reduce :-)
def part2(board : Board) : Int32
  board.reduce(0) do |acc, (y0, xs0)|
    acc + xs0.reduce(0) do |acc, x0|
      p0 = Vector.new(x0, y0)
      acc + board.drop_while { |y| y <= y0 }.reduce(0) do |acc, (y, line)|
        acc + line.drop_while { |x| x <= x0 }.reduce(0) do |acc, x|
          p = Vector.new(x, y)
          v = p0.vec(p).perp
          p1 = p0.translate(v)
          p2 = p.translate(v)
          if p1.on_board?(board) && p2.on_board?(board)
            acc + 1
          else
            acc
          end
        end
      end
    end
  end
end

board = read_board("day3.txt")
p1 = part1(board)
puts "Part1: #{p1}"
puts "Part2: #{p1 + part2(board)}"
