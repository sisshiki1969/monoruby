# frozen_string_literal: true

# Demo recording and playback for the Ruby DOOM port (../doom), loaded by
# bin/doom with `-r` when one of its demo flags is given. The game itself is not
# modified: this file prepends to Doom::Platform::GosuWindow.
#
# The simulation is deterministic -- every input reaches Game::World as one
# Ticcmd per tic, and the game's RNG is DOOM's fixed table -- so a demo is the
# starting conditions plus, for each tic, the ticcmd and the few things the
# window changes outside it (the selected weapon, a respawn, a cheat toggled
# from the menu, the monsters' aggression). Replaying them from the same start
# rebuilds the same world; the recording carries Game::StateHash checkpoints so
# a playback says so when it does not.
#
# Selected by environment variables, which bin/doom sets from its flags:
#
#   DOOM_DEMO_MODE   record | play | timedemo
#   DOOM_DEMO_FILE   the demo file
#   DOOM_DEMO_LOOP   (play) start the demo over when it ends, instead of quitting
#   DOOM_DEMO_SKILL  (record) 1-5, as the menu numbers them (default 3)
#   DOOM_DEMO_MAP    (record) map to start on (default E1M1)
#   DOOM_DIR         the doom checkout

require 'json'
require File.realpath(File.join(ENV.fetch('DOOM_DIR'), 'lib', 'doom'))

module DoomDemo
  MAGIC = "DOOMRB-DEMO 1\n"
  # Menu options that change the simulation, in the order of their event codes
  # (code 0 is a respawn).
  SIM_OPTIONS = %i[god_mode infinite_ammo all_weapons rubykaigi_mode].freeze
  EVENT_RESPAWN = 0
  FLAG_AGGRESSION = 1
  CHECK_INTERVAL = 35 # one state-hash checkpoint per second of game time

  Tic = Struct.new(:cmd, :weapon, :flags, :events)

  class Demo
    attr_accessor :header, :tics

    def initialize(header, tics = [])
      @header = header
      @tics = tics
    end

    def self.load(path)
      File.open(path, 'rb') do |f|
        raise "#{path}: not a doom demo" unless f.read(MAGIC.bytesize) == MAGIC

        header = JSON.parse(f.readline)
        tics = Array.new(header.fetch('tics')) do
          cmd = f.read(Doom::Game::Ticcmd::PACKED_SIZE)
          weapon, flags, count = f.read(3).unpack('CCC')
          events = Array.new(count) { f.read(2).unpack('CC') }
          Tic.new(cmd, weapon, flags, events)
        end
        new(header, tics)
      end
    end

    def save(path)
      @header['tics'] = @tics.size
      File.open(path, 'wb') do |f|
        f.write(MAGIC)
        f.write(JSON.generate(@header), "\n")
        @tics.each do |t|
          f.write(t.cmd, [t.weapon, t.flags, t.events.size].pack('CCC'))
          t.events.each { |e| f.write(e.pack('CC')) }
        end
      end
    end
  end

  def self.mode = ENV['DOOM_DEMO_MODE']&.to_sym
  def self.path = ENV.fetch('DOOM_DEMO_FILE')

  module Window
    def initialize(*args, **kw)
      super
      case DoomDemo.mode
      when :record then demo_begin_recording
      when :play, :timedemo then demo_begin_playback
      end
    end

    # -- setup --------------------------------------------------------------

    # Skip the title screen and start a fresh game from the header's
    # conditions. Recording and playback both come through here, so they start
    # from worlds built the same way.
    def demo_start(header)
      @menu&.instance_variable_set(:@state, Doom::Game::Menu::STATE_NONE)
      header['options'].each { |name, value| @menu.options[name.to_sym] = value } if @menu
      @skill = header['skill']
      # Before the world is built: its light effects draw their first timers
      # from the RNG as they are constructed.
      @random.index = header['rng']
      load_next_map(header['map'])
      apply_difficulty(header['skill'])
      @tic_accumulator = 0.0
      @demo_events = []
      @demo_pos = 0
      @demo_desync = nil
    end

    def demo_begin_recording
      skill = Integer(ENV.fetch('DOOM_DEMO_SKILL', '3')) - 1
      raise ArgumentError, 'DOOM_DEMO_SKILL must be 1-5' unless (0..4).cover?(skill)

      header = {
        'map' => ENV.fetch('DOOM_DEMO_MAP', @current_map),
        'skill' => skill,
        'options' => DoomDemo::SIM_OPTIONS.to_h { |o| [o.to_s, @menu ? @menu.options[o] : false] },
        'rng' => 0,
        'checks' => [],
      }
      demo_start(header)
      @demo =  DoomDemo::Demo.new(header)
      @demo_recording = true
      @demo_nest = 0
      warn "demo: recording to #{DoomDemo.path} (#{header['map']}, skill #{skill + 1}); " \
           'it ends at the level exit or when the window closes'
      at_exit { demo_stop_recording }
    end

    def demo_stop_recording
      return unless @demo_recording

      @demo_recording = false
      @demo.header['hash'] = @world.state_hash
      @demo.save(DoomDemo.path)
      warn "demo: wrote #{@demo.tics.size} tics (#{(@demo.tics.size / 35.0).round(1)}s) to #{DoomDemo.path}"
    end

    def demo_begin_playback
      @demo = DoomDemo::Demo.load(DoomDemo.path)
      @demo_playing = true
      @demo_timedemo = DoomDemo.mode == :timedemo
      @demo_loop = !@demo_timedemo && ENV['DOOM_DEMO_LOOP']
      demo_start(@demo.header)
      h = @demo.header
      warn "demo: playing #{DoomDemo.path} (#{h['map']}, skill #{h['skill'] + 1}, " \
           "#{@demo.tics.size} tics)"
    end

    # -- the tic loop -------------------------------------------------------

    def advance_local
      if @demo_playing
        demo_play_tics
      elsif @demo_recording
        demo_record_tics
      else
        super
      end
    end

    def demo_record_tics
      while @tic_accumulator >= 1.0
        @tic_accumulator -= 1.0
        # Run the quantised command, which is what playback will feed.
        packed = build_ticcmd.pack
        flags = @monster_ai.aggression ? DoomDemo::FLAG_AGGRESSION : 0
        @demo.tics << DoomDemo::Tic.new(packed, @player_state.weapon, flags, @demo_events)
        @demo_events = []
        @leveltime = @world.run_tic(@player.id => Doom::Game::Ticcmd.unpack(packed))
        @item_pickup.update_flash
        n = @demo.tics.size
        @demo.header['checks'] << [n, @world.state_hash] if (n % DoomDemo::CHECK_INTERVAL).zero?
      end
    end

    def demo_play_tics
      if @demo_timedemo
        # One tic per generated frame, as fast as the engine goes.
        @tic_accumulator = 1.0
        @demo_started_at ||= Process.clock_gettime(Process::CLOCK_MONOTONIC)
      end
      while @tic_accumulator >= 1.0
        @tic_accumulator -= 1.0
        tic = @demo.tics[@demo_pos]
        return demo_finished unless tic

        @demo_pos += 1
        tic.events.each do |code, value|
          if code == DoomDemo::EVENT_RESPAWN
            respawn_player
          else
            handle_option_toggle(DoomDemo::SIM_OPTIONS[code - 1], value == 1)
          end
        end
        @monster_ai.aggression = (tic.flags & DoomDemo::FLAG_AGGRESSION) != 0
        @player_state.weapon = tic.weapon
        @leveltime = @world.run_tic(@player.id => Doom::Game::Ticcmd.unpack(tic.cmd))
        @item_pickup.update_flash
        demo_check(@demo_pos)
      end
    end

    def demo_check(n)
      return if @demo_desync || (n % DoomDemo::CHECK_INTERVAL).nonzero?

      expected = @demo.header['checks'].assoc(n)&.last
      return if expected.nil? || expected == @world.state_hash

      @demo_desync = n
      warn "demo: DESYNC at tic #{n} (#{(n / 35.0).round(1)}s): " \
           "#{@world.state_hash_sections.inspect}"
    end

    def demo_finished
      n = @demo_pos
      if @demo_desync
        warn "demo: ended after #{n} tics, out of sync since tic #{@demo_desync}"
      elsif @world.state_hash == @demo.header['hash']
        warn "demo: ended after #{n} tics, in sync with the recording"
      else
        warn "demo: ended after #{n} tics, final state differs from the recording"
      end
      if @demo_timedemo
        secs = Process.clock_gettime(Process::CLOCK_MONOTONIC) - @demo_started_at
        warn format('timedemo: %d tics in %.2fs, %.1f tics/s', n, secs, n / secs)
      end

      if @demo_loop
        demo_start(@demo.header)
      else
        @demo_playing = false
        close
      end
    end

    # -- inputs outside the ticcmd -------------------------------------------

    def handle_input(delta_time)
      super unless @demo_playing
    end

    def button_down(id)
      # Escape quits a playback (the menu would start a game of its own);
      # the view keys (Z, R, M, B, ...) still work.
      if @demo_playing && !@intermission
        return close if id == Gosu::KB_ESCAPE
        return if [Gosu::KB_C, Gosu::KB_TAB, Gosu::MS_LEFT].include?(id)
      end
      super
    end

    def respawn_player
      demo_event(DoomDemo::EVENT_RESPAWN, 0) { super }
    end

    def handle_option_toggle(option, value)
      code = DoomDemo::SIM_OPTIONS.index(option)
      return super unless code

      demo_event(code + 1, value ? 1 : 0) { super }
    end

    # Record an event before the next tic. Only the outermost one: a respawn
    # re-applies the menu's cheats itself, and replaying it does the same.
    def demo_event(code, value)
      if @demo_recording
        @demo_events << [code, value] if @demo_nest.zero?
        @demo_nest += 1
        begin
          yield
        ensure
          @demo_nest -= 1
        end
      else
        yield
      end
    end

    def trigger_level_exit(exit_type)
      if @demo_playing
        demo_finished
      else
        demo_stop_recording
        super
      end
    end
  end
end

Doom::Platform::GosuWindow.prepend(DoomDemo::Window)
