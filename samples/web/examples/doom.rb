# Doom, on monoruby, in the browser.
#
# The engine is DOOM Ruby (https://github.com/khasinski/doom, GPL-2.0), a
# port of the 1993 engine to plain Ruby; the levels and graphics are
# Freedoom's (https://freedoom.github.io, BSD). samples/web/setup.sh
# fetches both and the page mounts them at /opt/doom. This file is only
# the front end the gem's Gosu window is on a desktop: it turns key
# events into the engine's ticcmds, runs the simulation at 35 tics a
# second, and writes every frame to standard output as an 8-bit BMP
# image, which the page draws.
#
#   W S / up down     walk          A D            strafe
#   left right        turn          Ctrl, Shift, X fire
#   Space, E          use (doors)   1-7            weapons
#   Escape            quit
#
# Click the image first. Without a keyboard (standard input at end of
# file) the player takes a short walk instead, and the program exits.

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

class Front
  WIDTH = Doom::Render::SCREEN_WIDTH
  HEIGHT = Doom::Render::SCREEN_HEIGHT
  TIC = Doom::Game::World::TIC_SECONDS
  TURN = 3.0            # degrees a tic, as the gem's window turns
  MAX_TICS = 5          # per frame: below 7 frames a second the game slows down
  WALK_TICS = 105       # the walk without a keyboard: three seconds
  SKILL = Doom::Game::Menu::SKILL_MEDIUM
  FIRE = %w[ControlLeft ControlRight ShiftLeft ShiftRight KeyX].freeze
  USE = %w[Space KeyE].freeze

  def initialize(wad_path, map_name)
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
    @input = +""
    @keyboard = true
    @frames = 0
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
  # released, in the names of a browser's KeyboardEvent.code.
  def read_keys(wait)
    return sleep([wait, 0].max) unless @keyboard
    return unless wait <= 0 || $stdin.wait_readable(wait)

    case chunk = $stdin.read_nonblock(4096, exception: false)
    when nil then @keyboard = false
    when String
      @input << chunk
      while (line = @input.slice!(/\A.*\n/))
        code = line[1..].strip
        if line.start_with?("+")
          @keys[code] = @tapped[code] = true
        else
          @keys.delete(code)
        end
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

  def render
    @animations.update(@leveltime || 0)
    @status_bar.update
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
    @state.damage_count = 8 if @state.dead # stay red
    palette = @pickup.pickup_flash > 0 ? 9 : @state.damage_count.clamp(0, 8)
    $stdout.write(@headers[palette], screen.pack("C*"))
    $stdout.flush
    @frames += 1
  end

  def run
    started = clock
    due = started
    walked = 0
    read_keys(0)
    loop do
      now = clock
      read_keys(due - now)
      break if down?("Escape")
      now = clock
      tics = 0
      while due <= now && tics < MAX_TICS
        tic(@keyboard ? ticcmd : walk(walked))
        walked += 1 unless @keyboard
        due += TIC
        tics += 1
      end
      due = now if due < now # too slow for 35 tics a second: let them go
      render if tics > 0
      break if !@keyboard && walked >= WALK_TICS
    end
    seconds = clock - started
    warn format("doom: %d frames in %.1f s, %.1f frames a second", @frames, seconds, @frames / seconds)
  end
end

$stdout.binmode
$stdout.sync = false
Front.new(wad_path, ARGV[1] || "E1M1").run
