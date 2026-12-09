# Doom, on monoruby, in the browser.
#
# The engine is DOOM Ruby (https://github.com/khasinski/doom, GPL-2.0), a
# port of the 1993 engine to plain Ruby; the levels and graphics are
# Freedoom's (https://freedoom.github.io, BSD). samples/web/setup.sh
# fetches both and the page mounts them at /opt/doom. This file is only
# the front end the gem's Gosu window is on a desktop: it turns key
# events into the engine's ticcmds, runs the simulation at 35 tics a
# second, and writes every frame to standard output as an 8-bit BMP
# image, which the page draws. Where there is more than one CPU, forked
# processes draw the frames, several at once (Front#frame).
#
#   W S / up down     walk          A D            strafe
#   left right        turn          Ctrl, Shift, X fire
#   Space, E          use (doors)   1-7            weapons
#   Escape            quit
#
# Click the image first. Without a keyboard (standard input at end of
# file) the player takes a short walk instead, and the program exits.

require "etc"

home = ENV.fetch("DOOM_HOME", "/opt/doom")
wad_path = ARGV[0] || File.join(home, "freedoom1.wad")
unless File.exist?(wad_path) && File.directory?(File.join(home, "lib"))
  abort "doom: nothing at #{home} (was samples/web/setup.sh run with DOOM=0?)"
end
$LOAD_PATH.unshift File.join(home, "lib")

# Everything of the gem but its window, sound, network and GPU renderers.
%w[
  wad/reader wad/palette wad/colormap wad/flat wad/patch wad/texture
  wad/sprite wad/hud_graphics map/data
  game/random game/geometry game/state_hash game/player_state game/player
  game/ticcmd game/player_physics game/sector_actions game/animations
  game/item_pickup game/combat game/sector_effects game/monster_ai
  game/world game/menu
  render/font render/renderer render/status_bar render/weapon_renderer
  platform/window_logic
].each { |file| require "doom/#{file}" }

# The engine's sight check is flat: a wall or a closed door blocks it, a
# difference in height never does, so a monster down in a pit sees, and
# shoots, a player whom the edge of the floor hides from it (and it from
# the player: being shot by nothing in view). This one also follows the
# heights, as the original game's P_CheckSight does: looking from the
# monster's eyes, every step in a floor or a ceiling on the way narrows
# the range of slopes that is still open, and when nothing of the target
# is left in it, the target is out of sight.
module SightWithHeight
  BODY = 56.0       # how tall the target is
  EYE = BODY * 0.75 # where the looker's eyes are

  def has_line_of_sight?(x1, y1, x2, y2)
    from = @map.sector_at(x1, y1)
    to = @map.sector_at(x2, y2)
    return super unless from && to

    eye = from.floor_height + EYE
    bottom = to.floor_height - eye # slopes: heights over the whole distance
    top = bottom + BODY
    dx = x2 - x1
    dy = y2 - y1
    @map.linedefs.each do |line|
      a = @map.vertices[line.v1]
      b = @map.vertices[line.v2]
      ex = b.x - a.x
      ey = b.y - a.y
      denom = (dx * ey) - (dy * ex)
      next if denom.abs < 0.001

      along = (((a.x - x1) * ey) - ((a.y - y1) * ex)).to_f / denom # of the sight line
      across = (((a.x - x1) * dy) - ((a.y - y1) * dx)).to_f / denom # of the wall
      next unless along > 0.0 && along < 1.0 && across >= 0.0 && across <= 1.0
      return false if line.sidedef_left == 0xFFFF

      front = @map.sectors[@map.sidedefs[line.sidedef_right].sector]
      back = @map.sectors[@map.sidedefs[line.sidedef_left].sector]
      floor = [front.floor_height, back.floor_height].max
      ceiling = [front.ceiling_height, back.ceiling_height].min
      return false if ceiling - floor < 1

      if front.floor_height != back.floor_height
        slope = (floor - eye) / along
        bottom = slope if slope > bottom
      end
      if front.ceiling_height != back.ceiling_height
        slope = (ceiling - eye) / along
        top = slope if slope < top
      end
      return false if top <= bottom
    end
    true
  end
end
Doom::Game::MonsterAI.prepend(SightWithHeight)

# The engine reads the WAD lump by lump, as each is first needed, by
# seeking in one open file. The processes that draw frames (Front#frame)
# are forked from this one and share that file and its position, so two
# of them reading at once would get each other's lumps. Reading at an
# offset moves nothing.
module ReadAtOffset
  def read_lump_at(entry)
    (@pwad_files || []).each do |pwad|
      return pwad.read_lump_own(entry) if pwad.directory.include?(entry)
    end
    read_lump_own(entry)
  end

  def read_lump_own(entry) = @file.pread(entry.size, entry.offset)
end
Doom::Wad::Reader.prepend(ReadAtOffset)

class Front
  WIDTH = Doom::Render::SCREEN_WIDTH
  HEIGHT = Doom::Render::SCREEN_HEIGHT
  TIC = Doom::Game::World::TIC_SECONDS
  TURN = 3.0            # degrees a tic, as the gem's window turns
  MAX_TICS = 5          # at once: below 7 a second of them, the game slows down
  WARM_FRAMES = 8       # drawn here before any is drawn by a forked process,
  REFRESH = 16          # and one in so many after that (see #frame)
  SLOW = 1.75           # times the usual: a forked frame that sends them back
  WALK_TICS = 105       # the walk without a keyboard: three seconds
  SKILL = Doom::Game::Menu::SKILL_MEDIUM
  FIRE = %w[ControlLeft ControlRight ShiftLeft ShiftRight KeyX].freeze
  USE = %w[Space KeyE].freeze

  # How many processes to draw frames with: one a CPU, keeping one CPU
  # for the game itself where there are more than two.
  def self.workers
    return ENV["DOOM_WORKERS"].to_i if ENV["DOOM_WORKERS"]

    cpus = Etc.nprocessors
    cpus < 2 ? 0 : [cpus - 1, 2].max
  end

  def initialize(wad_path, map_name, workers = Front.workers)
    @wad = Doom::Wad::Reader.new(wad_path)
    @palette = Doom::Wad::Palette.load(@wad)
    @colormap = Doom::Wad::Colormap.load(@wad)
    @flats = Doom::Wad::Flat.load_all(@wad)
    @textures = Doom::Wad::TextureManager.new(@wad)
    @sprites = Doom::Wad::SpriteManager.new(@wad)
    @hud = Doom::Wad::HudGraphics.new(@wad)
    @font = Doom::Render::Font.new(@wad, @hud)
    @animations = Doom::Game::Animations.new(@textures.texture_names, @flats.map(&:name))
    @random = Doom::Game::Random.new(0)
    # A BMP header for each of the WAD's 14 palettes: the normal one, the
    # reds of being hurt, the yellow of a pickup.
    @headers = 14.times.map { |i| bmp_header(Doom::Wad::Palette.load(@wad, i)) }
    @keys = {}    # held down
    @tapped = {}  # went down since the last tic, if only for a moment
    @events = []  # read and not yet applied: [when or nil, code, down?]
    @skew = nil   # our clock less the sender's, as near as an event showed
    @quit = false
    @input = +""
    @keyboard = true
    @frames = 0
    @workers = workers # processes drawing frames at once; 0: this one draws
    @live = {}         # the running ones: pid => [when it began, its pipe]
    @turn = nil        # reads a byte once the last forked frame is out
    @frame_time = 0.0  # what a frame takes, start to shown, of late
    @own = []          # what each frame drawn here took, since they began
    @need = WARM_FRAMES # how many of them there must be,
    @warm = false      # and whether there were enough: see #frame
    @last_start = -1.0
    @forked = 0
    load_map(map_name)
  end

  # An 8-bit, top-down BMP of the screen's size, up to the pixels.
  def bmp_header(palette)
    offset = 14 + 40 + 1024
    ["BM", offset + WIDTH * HEIGHT, 0, offset,
     40, WIDTH, -HEIGHT, 1, 8, 0, WIDTH * HEIGHT, 2835, 2835, 256, 0].pack("a2VVVVl<l<vvVVl<l<VV") +
      palette.colors.map { |r, g, b| [b, g, r, 0].pack("C4") }.join
  end

  def load_map(name)
    @map_name = name
    map = Doom::Map::MapData.load(@wad, name)
    @renderer = Doom::Render::Renderer.new(@wad, map, @textures, @palette, @colormap, @flats, @sprites, @animations)
    hidden = Doom::Platform::WindowLogic.skill_hidden(SKILL, map.things)
    @world = Doom::Game::World.new(map, sprites: @sprites, random: @random, skill_hidden: hidden)
    @world.monster_ai.aggression = true
    @player = @world.add_player
    bind
    warn "doom: #{name}"
  end

  # The world rebuilds these when a level restarts.
  def bind
    @state = @player.state
    @status_bar ||= Doom::Render::StatusBar.new(@hud, @state)
    @weapon ||= Doom::Render::WeaponRenderer.new(@hud, @state)
    @status_bar.player = @state
    @weapon.player = @state
    @pickup = @world.item_pickup
  end

  def clock = Process.clock_gettime(Process::CLOCK_MONOTONIC)

  def down?(*codes) = codes.any? { |code| @keys[code] || @tapped[code] }

  # Key events are lines on standard input: "+KeyW" pressed, "-KeyW"
  # released, in the names of a browser's KeyboardEvent.code, then, if
  # the sender has one, the time of the event in milliseconds on a clock
  # of its own. Read here, they wait for the tic they belong to.
  def read_keys
    case chunk = $stdin.read_nonblock(4096, exception: false)
    when nil then @keyboard = false
    when String
      @input << chunk
      now = clock
      while (line = @input.slice!(/\A.*\n/))
        code, at = line[1..].split
        next unless code

        if at
          # The event that took the least time to get here tells how far
          # the sender's clock is from ours, near enough.
          at = at.to_f / 1000
          @skew = now - at if @skew.nil? || now - at < @skew
        end
        @events << [at, code, line.start_with?("+")]
      end
    end
  end

  # Apply the key events that had happened by `time` on our clock, or all
  # of them: a key pressed for a third of a slow frame then moves the
  # player for a third of that frame's tics, not for one of them or all.
  def apply_keys(time = nil)
    until @events.empty?
      at, code, down = @events.first
      break if time && at && at + @skew > time

      @events.shift
      if down
        @keys[code] = @tapped[code] = true
        @quit = true if code == "Escape"
      else
        @keys.delete(code)
      end
    end
  end

  def ticcmd
    return Doom::Game::Ticcmd.none if @state.dead

    forward = (down?("KeyW", "ArrowUp") ? 1.0 : 0.0) - (down?("KeyS", "ArrowDown") ? 1.0 : 0.0)
    side = (down?("KeyD") ? 1.0 : 0.0) - (down?("KeyA") ? 1.0 : 0.0)
    turn = (down?("ArrowLeft") ? TURN : 0.0) - (down?("ArrowRight") ? TURN : 0.0)
    buttons = 0
    buttons |= Doom::Game::Ticcmd::BTN_FIRE if down?(*FIRE)
    buttons |= Doom::Game::Ticcmd::BTN_USE if down?(*USE)
    Doom::Game::Ticcmd.new(forward, side, turn, buttons)
  end

  # The walk without a keyboard: ahead, turning one way and then the other.
  def walk(tic)
    Doom::Game::Ticcmd.new(1.0, 0.0, tic < WALK_TICS / 2 ? TURN / 3 : -TURN / 3, 0)
  end

  def tic(cmd)
    if @state.dead
      if @state.death_tic > 35 && down?(*FIRE, *USE)
        @world.restart_level(@player)
        bind
      end
    else
      7.times { |i| @state.switch_weapon(i) if down?("Digit#{i + 1}") }
    end
    @leveltime = @world.run_tic(@player.id => cmd)
    @tapped.clear
    @pickup.update_flash
    next_map if @world.exit_triggered
  end

  # The gem shows an intermission screen here; this goes straight on.
  def next_map
    episode, mission = @map_name.scan(/\d/).map(&:to_i)
    mission = @world.exit_triggered == :secret ? 9 : (mission % 8) + 1
    name = "E#{episode}M#{mission}"
    name = "E#{episode}M1" unless @wad.directory.any? { |lump| lump.name == name }
    load_map(name)
  end

  # A frame in two steps. What changes with every frame shown (the
  # animations, the face in the status bar, the tint) changes here:
  def prepare
    @animations.update(@leveltime || 0)
    @status_bar.update
    @state.damage_count = 8 if @state.dead # stay red
    @tint = @pickup.pickup_flash > 0 ? 9 : @state.damage_count.clamp(0, 8)
  end

  # and the picture is drawn here, from the world as it is, changing
  # nothing a later frame depends on, so that a forked process can do it.
  def draw
    @renderer.hidden_things = @world.hidden_things
    @renderer.players = @world.players
    @renderer.view_player = @player
    @renderer.combat = @world.combat
    @renderer.monster_ai = @world.monster_ai
    @renderer.leveltime = @leveltime || 0
    @renderer.apply_view(*@player.view_pose(1.0))
    @renderer.render_frame
    screen = @renderer.framebuffer
    @weapon.render(screen) unless @state.dead
    @status_bar.render(screen)
    @font.draw_text(screen, @pickup.pickup_message, 2, 2) if @pickup.pickup_message && @pickup.message_tics > 0
    screen.pack("C*")
  end

  def show(pixels)
    $stdout.write(@headers[@tint], pixels)
    $stdout.flush
  end

  # Wait until the last forked frame is out: its process writes a byte
  # (or dies, which reads as the end of the pipe) when it is.
  def await_turn
    @turn&.read(1)
    @turn = nil
  end

  # Start a frame. Drawing takes several times as long as everything
  # else, so with more than one CPU it is done by forked processes,
  # `@workers` of them at once: each draws the world as it was when it
  # was forked, shows the picture after the one before it, and exits,
  # while this process goes on with the game. A child's work is lost with
  # it, though: the textures it composed, the code the JIT compiled
  # there, and the next child does it all again. So the first frames are
  # drawn here, where both stay, until they stop getting faster; after
  # that one in REFRESH is; and when a forked frame takes much longer
  # than those before it, which is what something new in view looks
  # like (a monster's sprites and the code that moves it), a few more
  # are (#reap).
  def frame(now)
    prepare
    @last_start = now
    if @workers > 0 && (@warm ||= warm?) && @frames % REFRESH != 0
      turn, done = IO.pipe
      before = @turn
      pid = fork do
        turn.close
        GC.disable # its heap goes with it, and marking would copy the parent's
        pixels = draw
        before&.read(1)
        show(pixels)
        done.write("x")
        exit!(0)
      end
      done.close
      @turn = turn
      @live[pid] = [now, turn]
      @forked += 1
    else
      pixels = draw
      await_turn
      show(pixels)
      @frame_time = clock - now
      @own << @frame_time unless @warm
      # Those that ended meanwhile are collected late: no measure of them.
      @live.each_value { |child| child[0] = nil }
    end
    @frames += 1
  end

  # Whether enough frames were drawn here: `@need` of them, and the last
  # one no faster than the one before by a tenth. The walk without a
  # keyboard is too short to wait for that.
  def warm?
    count = @own.size
    return false if count < @need
    return true if !@keyboard || count >= 32

    @own[-1] >= 0.9 * @own[-2]
  end

  # Whether a frame may start: always, drawing them here one after
  # another; forking them, when a worker is free and the last frame
  # started long enough ago to keep them evenly apart.
  def room?(now)
    return true if @workers == 0 || !@warm

    @live.size < @workers && now - @last_start >= @frame_time / @workers * 0.9
  end

  # Sleep until `time`, or a key event, or the end of the forked process
  # that is due next (they end in the order they began, and the end
  # closes the pipe that says its frame is out).
  def pause(time)
    waiting = []
    waiting << $stdin if @keyboard
    waiting << @live.first[1][1] unless @live.empty?
    wait = time - clock
    if waiting.empty?
      sleep(wait) if wait > 0
    elsif wait > 0
      ready, = IO.select(waiting, nil, nil, wait)
      ended = ready && !@live.empty? && ready.include?(@live.first[1][1])
    end
    read_keys if @keyboard
    reap(ended ? 1 : 0) unless @live.empty?
    # Not to wait for one that is already late to end: see #frame.
    started, = @live.first&.last
    cool if started && clock - started > SLOW * @frame_time
  end

  # Have the next frames drawn here again.
  def cool
    return unless @warm

    @warm = false
    @need = 3
    @own.clear
  end

  # Collect the forked processes that are done, waiting for the next
  # `await` of them. One that failed is the last one forked.
  def reap(await = 0)
    until @live.empty?
      pid = Process.wait(-1, await > 0 ? 0 : Process::WNOHANG) or break
      await -= 1
      started, turn = @live.delete(pid)
      next unless turn

      turn.close
      @turn = nil if turn.equal?(@turn) # its frame is out
      if !$?.success?
        if @workers > 0
          warn "doom: a forked frame failed (#{$?.inspect}): drawing them here from now on"
          @workers = 0
        end
      elsif started
        took = clock - started
        cool if took > SLOW * @frame_time
        @frame_time += (took - @frame_time) / 4
      end
    end
  end

  def run
    started = clock
    due = started
    walked = 0
    moved = false # the world, since the last frame started
    workers = @workers
    loop do
      pause(due)
      now = clock
      # The tics that are due, each with the key events that had happened
      # by its time and the last one with the rest. No more than MAX_TICS
      # at once: when frames take longer than that, the game slows down.
      count = due <= now ? [((now - due) / TIC).floor + 1, MAX_TICS].min : 0
      count.times do |i|
        apply_keys(i < count - 1 ? due : nil)
        tic(@keyboard ? ticcmd : walk(walked))
        walked += 1 unless @keyboard
        due += TIC
      end
      break if @quit
      due = now if due < now # too slow for 35 tics a second: let them go
      moved ||= count > 0
      if moved && room?(now)
        frame(now)
        moved = false
      end
      break if !@keyboard && walked >= WALK_TICS
    end
    reap(@live.size)
    seconds = clock - started
    forked = @forked > 0 ? format(", %d of them drawn by %d forked processes", @forked, workers) : ""
    warn format("doom: %d frames in %.1f s, %.1f frames a second%s", @frames, seconds, @frames / seconds, forked)
  end
end

$stdout.binmode
$stdout.sync = false
Front.new(wad_path, ARGV[1] || "E1M1").run
