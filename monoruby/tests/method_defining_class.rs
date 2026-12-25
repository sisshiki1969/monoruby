//! What a Method shows when its owner only re-declared the visibility, or
//! made an alias, of an inherited method: the class the body was defined in
//! (#3125). `==` and `hash` go by that class too.

extern crate monoruby;
use monoruby::tests::*;

#[test]
fn inspect_names_the_defining_class() {
    run_test_once(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          module MdK; def km = 1; end
          class MdA; include MdK; attr_reader :r; def ch = 1; def al = 1; def self.sm = 1; def z = 1; end
          class MdB < MdA; private :ch, :km, :puts, :r; alias ch2 ch; end
          class MdC < MdB; public :ch; end
          class MdD < MdC; end
          class MdE < MdA; alias xal al; private :xal; end
          class MdF < MdE; public :xal; end
          module MdM; include MdK; private :km; end
          class MdG; include MdM; end
          class MdH < MdA; class << self; private :sm; end; end
          class MdI < MdA; def z = super; private :z; end
          class MdP < MdA; prepend(MdPM = Module.new { def foo = 1; def ch = super }); private :ch; end
          show = ->(m) { m.inspect[/\A\S+ [^ (]+(\([^ )]+\))?[#.]\w+(\(\w+\))?/] }
          $md = []
          {MdB => %i[ch km puts r ch2 z], MdC => %i[ch km], MdD => %i[ch], MdE => %i[xal al], MdF => %i[xal],
           MdG => %i[km], MdI => %i[z], MdP => %i[ch foo]}.each do |c, ms|
            ms.each do |m|
              u = c.instance_method(m)
              $md << [show.(u), show.(c.new.method(m)), show.(c.new.method(m).unbind), show.(u.bind(c.new)), u.owner.to_s]
            end
          end
          $md << show.(MdM.instance_method(:km)) << show.(MdH.method(:sm)) << MdH.method(:sm).owner.to_s
          $md << show.(MdH.method(:sm).unbind)
          o = MdA.new
          class << o; private :ch; end
          $md << show.(o.method(:ch)) << show.(o.singleton_class.instance_method(:ch))
          module MdR
            refine(MdA) { private :ch, :km; $md << instance_method(:ch).inspect[/A#ch/] << instance_method(:km).inspect[/K#km/] }
          end
          a = MdA.instance_method(:ch)
          b = MdB.instance_method(:ch)
          $md << [a == b, a.eql?(b), a.hash == b.hash, {a => 1}[b], MdI.instance_method(:z) == MdA.instance_method(:z)]
          x = MdB.new
          $md << [x.method(:km) == x.method(:km), MdB.instance_method(:km).bind(x) == x.method(:km)]
          class MdB; def ch = 2; end
          $md << show.(MdB.instance_method(:ch)) << (MdB.instance_method(:ch) == a)
        RUBY
        $md
        "##,
    );
}

/// `undef_method` leaves no method to remove (#3139).
#[test]
fn remove_method_of_an_undefined_one() {
    run_test_once(
        r##"
        class RuA; def m = :a; def n = :n; end
        class RuB < RuA; undef_method :m; private :n; def self.method_removed(x) = $ru << x; end
        $ru = []
        try = proc { |&b| begin; b.call; rescue NameError => e; [e.class, e.message, e.name]; end }
        [
          try.() { RuB.send(:remove_method, :m) }, try.() { RuB.new.m },
          try.() { class RuB; def m = :b; end; RuB.send(:remove_method, :m) }, try.() { RuB.new.m },
          try.() { RuB.send(:remove_method, :n) }, try.() { RuB.new.n },
          try.() { RuB.send(:remove_method, :zork) },
          $ru,
        ]
        "##,
    );
}
