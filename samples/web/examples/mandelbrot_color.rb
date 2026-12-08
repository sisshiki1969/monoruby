# The Mandelbrot set in colour, written to standard output as a binary PPM
# pixmap (P6), which the page draws row by row as it arrives.
#
# A point outside the set is coloured by how soon it escapes; the escape
# count is made continuous ("smooth colouring") so that the bands of the
# plain count blend into each other. A point inside is black.

WIDTH = 600
HEIGHT = 400
MAX_ITER = 300
BAILOUT = 256.0 * 256.0 # far out, which is what makes the count smooth

# The region of the complex plane to draw, centred on the real axis.
RE_MIN = -2.4
RE_MAX = 1.2
IM_MAX = (RE_MAX - RE_MIN) * HEIGHT / WIDTH / 2

# A cyclic palette of 256 colours: three cosines a third of a turn apart
# would be a rainbow; these phases give night blue, white, orange, black.
PALETTE = Array.new(256) do |i|
  t = 2 * Math::PI * i / 256
  [0.0, 0.11, 0.27].map { |phase| (127.5 - 127.5 * Math.cos(t + 2 * Math::PI * phase)).round }
end

LOG2 = Math.log(2.0)

print "P6\n#{WIDTH} #{HEIGHT}\n255\n"

HEIGHT.times do |y|
  row = "".b
  ci = IM_MAX - 2 * IM_MAX * y / HEIGHT
  WIDTH.times do |x|
    cr = RE_MIN + (RE_MAX - RE_MIN) * x / WIDTH
    zr = 0.0
    zi = 0.0
    n = 0
    while n < MAX_ITER
      zr2 = zr * zr
      zi2 = zi * zi
      break if zr2 + zi2 > BAILOUT
      zi = 2.0 * zr * zi + ci
      zr = zr2 - zi2 + cr
      n += 1
    end
    if n == MAX_ITER
      row << 0 << 0 << 0
    else
      # n + 1 - log2(log2(|z|)): the count as a real number.
      smooth = n + 1 - Math.log(Math.log(zr * zr + zi * zi) / (2 * LOG2)) / LOG2
      r, g, b = PALETTE[(smooth * 6).to_i & 255]
      row << r << g << b
    end
  end
  print row
end
