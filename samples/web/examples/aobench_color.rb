# coding: US-ASCII

# AO render benchmark, in color
# Original program (C) Syoyo Fujita in Javascript (and other languages)
#      https://code.google.com/p/aobench/
# Ruby(yarv2llvm) version by Hideki Miura
#
# This is benchmark/app_aobench.rb of the monoruby repository with color
# added: the spheres and the floor have a color of their own, the floor is
# a checkerboard, there is a sky, and the light a point receives from its
# surroundings carries the color of what it comes from (the sky, or a
# sphere or the floor nearby). The rays cast are the benchmark's: 2 x 2
# per pixel, and 8 x 8 ambient-occlusion rays from every hit. The image is
# written to standard output as a binary PPM (P6), which the page draws
# row by row.

IMAGE_WIDTH = 256
IMAGE_HEIGHT = IMAGE_WIDTH
NSUBSAMPLES = 2
NAO_SAMPLES = 8

# The ambient-occlusion sampling draws from `rand`; with a fixed seed every
# run renders the same image.
srand(0)

class Vec
  def initialize(x, y, z)
    @x = x
    @y = y
    @z = z
  end

  attr_accessor :x, :y, :z

  def vadd(b)
    Vec.new(@x + b.x, @y + b.y, @z + b.z)
  end

  def vsub(b)
    Vec.new(@x - b.x, @y - b.y, @z - b.z)
  end

  def vcross(b)
    Vec.new(@y * b.z - @z * b.y,
            @z * b.x - @x * b.z,
            @x * b.y - @y * b.x)
  end

  def vdot(b)
    @x * b.x + @y * b.y + @z * b.z
  end

  def vlength
    Math.sqrt(@x * @x + @y * @y + @z * @z)
  end

  def vnormalize
    len = vlength
    v = Vec.new(@x, @y, @z)
    if len > 1.0e-17 then
      v.x = v.x / len
      v.y = v.y / len
      v.z = v.z / len
    end
    v
  end
end


class Sphere
  def initialize(center, radius, color)
    @center = center
    @radius = radius
    @color = color
  end

  attr_reader :center, :radius

  def intersect(ray, isect)
    #puts "sphere intersect"
    rs = ray.org.vsub(@center)
    b = rs.vdot(ray.dir)
    c = rs.vdot(rs) - (@radius * @radius)
    d = b * b - c
    if d > 0.0 then
      t = - b - Math.sqrt(d)

      if t > 0.0 and t < isect.t then
        isect.t = t
        isect.hit = true
        isect.col = @color
        isect.pl = Vec.new(ray.org.x + ray.dir.x * t,
                          ray.org.y + ray.dir.y * t,
                          ray.org.z + ray.dir.z * t)
        n = isect.pl.vsub(@center)
        isect.n = n.vnormalize
      else
        0.0
      end
    end
    nil
  end
end

class Plane
  def initialize(p, n, color, other)
    @p = p
    @n = n
    @color = color
    @other = other
  end

  def intersect(ray, isect)
    d = -@p.vdot(@n)
    v = ray.dir.vdot(@n)
    v0 = v
    if v < 0.0 then
      v0 = -v
    end
    if v0 < 1.0e-17 then
      return
    end
    
    t = -(ray.org.vdot(@n) + d) / v
    
    if t > 0.0 and t < isect.t then
      isect.hit = true
      isect.t = t
      isect.n = @n
      isect.pl = Vec.new(ray.org.x + t * ray.dir.x,
                        ray.org.y + t * ray.dir.y,
                        ray.org.z + t * ray.dir.z)
      # A checkerboard of half-unit squares.
      checker = (isect.pl.x * 2.0).floor + (isect.pl.z * 2.0).floor
      isect.col = checker.even? ? @color : @other
    end
    nil
  end
end

class Ray
  def initialize(org, dir)
    @org = org
    @dir = dir
  end

  attr_accessor :org, :dir
end

class Isect
  def initialize
    @t = 10000000.0
    @hit = false
    @col = nil
    @pl = Vec.new(0.0, 0.0, 0.0)
    @n = Vec.new(0.0, 0.0, 0.0)
  end

  attr_accessor :t, :hit, :col, :pl, :n
end

# The sky in a direction `y` up: white at the horizon, blue overhead.
SKY_R = 0.5
SKY_G = 0.3

def sky(dir)
  t = dir.y
  t = 0.0 if t < 0.0
  Vec.new(1.0 - SKY_R * t, 1.0 - SKY_G * t, 1.0)
end

def clamp(f)
  i = f * 255.5
  if i > 255.0 then
    i = 255.0
  end
  if i < 0.0 then
    i = 0.0
  end
  i.to_i
end

def otherBasis(basis, n)
  basis[2] = Vec.new(n.x, n.y, n.z)
  basis[1] = Vec.new(0.0, 0.0, 0.0)

  if n.x < 0.6 and n.x > -0.6 then
    basis[1].x = 1.0
  elsif n.y < 0.6 and n.y > -0.6 then
    basis[1].y = 1.0
  elsif n.z < 0.6 and n.z > -0.6 then
    basis[1].z = 1.0
  else
    basis[1].x = 1.0
  end

  basis[0] = basis[1].vcross(basis[2])
  basis[0] = basis[0].vnormalize

  basis[1] = basis[2].vcross(basis[0])
  basis[1] = basis[1].vnormalize
end

class Scene
  def initialize
    @spheres = Array.new
    @spheres[0] = Sphere.new(Vec.new(-2.0, 0.0, -3.5), 0.5, Vec.new(1.0, 0.35, 0.3))
    @spheres[1] = Sphere.new(Vec.new(-0.5, 0.0, -3.0), 0.5, Vec.new(0.35, 0.9, 0.4))
    @spheres[2] = Sphere.new(Vec.new(1.0, 0.0, -2.2), 0.5, Vec.new(0.35, 0.5, 1.0))
    @plane = Plane.new(Vec.new(0.0, -0.5, 0.0), Vec.new(0.0, 1.0, 0.0),
                       Vec.new(1.0, 1.0, 0.95), Vec.new(0.6, 0.55, 0.5))
  end

  def ambient_occlusion(isect)
    basis = Array.new
    otherBasis(basis, isect.n)

    ntheta    = NAO_SAMPLES
    nphi      = NAO_SAMPLES
    eps       = 0.0001
    lr = 0.0
    lg = 0.0
    lb = 0.0
    
    p0 = Vec.new(isect.pl.x + eps * isect.n.x,
    isect.pl.y + eps * isect.n.y,
    isect.pl.z + eps * isect.n.z)
    nphi.times do |j|
      ntheta.times do |i|
        r = rand
        phi = 2.0 * 3.14159265 * rand
        x = Math.cos(phi) * Math.sqrt(1.0 - r)
        y = Math.sin(phi) * Math.sqrt(1.0 - r)
        z = Math.sqrt(r)
        
        rx = x * basis[0].x + y * basis[1].x + z * basis[2].x
        ry = x * basis[0].y + y * basis[1].y + z * basis[2].y
        rz = x * basis[0].z + y * basis[1].z + z * basis[2].z
        
        raydir = Vec.new(rx, ry, rz)
        ray = Ray.new(p0, raydir)
        
        occisect = Isect.new
        @spheres[0].intersect(ray, occisect)
        @spheres[1].intersect(ray, occisect)
        @spheres[2].intersect(ray, occisect)
        @plane.intersect(ray, occisect)
        if occisect.hit then
          # Occluded: what is in the way sends on a little of its own color.
          c = occisect.col
          lr += 0.25 * c.x
          lg += 0.25 * c.y
          lb += 0.25 * c.z
        else
          # The sky this ray reaches, as in `sky`.
          up = ry < 0.0 ? 0.0 : ry
          lr += 1.0 - SKY_R * up
          lg += 1.0 - SKY_G * up
          lb += 1.0
        end
      end
    end
    n = ntheta.to_f * nphi.to_f
    c = isect.col

    Vec.new(c.x * lr / n, c.y * lg / n, c.z * lb / n)
  end

  def render(w, h, nsubsamples)
    nsf = nsubsamples.to_f
    h.times do |y|
      w.times do |x|
        rad = Vec.new(0.0, 0.0, 0.0)

        # Subsampling
        nsubsamples.times do |v|
          nsubsamples.times do |u|
            wf = w.to_f
            hf = h.to_f
            xf = x.to_f
            yf = y.to_f
            uf = u.to_f
            vf = v.to_f
            
            px = (xf + (uf / nsf) - (wf / 2.0)) / (wf / 2.0)
            py = -(yf + (vf / nsf) - (hf / 2.0)) / (hf / 2.0)
            
            eye = Vec.new(px, py, -1.0).vnormalize
            
            ray = Ray.new(Vec.new(0.0, 0.0, 0.0), eye)
            
            isect = Isect.new
            
            @spheres[0].intersect(ray, isect)
            @spheres[1].intersect(ray, isect)
            @spheres[2].intersect(ray, isect)
            @plane.intersect(ray, isect)
            col = isect.hit ? ambient_occlusion(isect) : sky(eye)
            rad.x = rad.x + col.x
            rad.y = rad.y + col.y
            rad.z = rad.z + col.z
          end
        end
        r = rad.x / (nsf * nsf)
        g = rad.y / (nsf * nsf)
        b = rad.z / (nsf * nsf)
        print clamp(r).chr
        print clamp(g).chr
        print clamp(b).chr
      end
      nil
    end

    nil
  end
end

puts("P6")
puts("#{IMAGE_WIDTH} #{IMAGE_HEIGHT}")
puts("255")
Scene.new.render(IMAGE_WIDTH, IMAGE_HEIGHT, NSUBSAMPLES)
