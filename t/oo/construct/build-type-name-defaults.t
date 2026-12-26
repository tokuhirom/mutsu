# BUILD parameters `:$!x = Num` (a type name) and `UInt:D` attributes bind
# through the lean construction step. Each shape is built more than once: the
# first construction resolves the type name, later ones reuse it.
use Test;

plan 26;

class Plain { has $.t; submethod BUILD(:$!t = Num) {} }
for 1..3 { is-deeply Plain.new.t, Num, "omitted: the type object, construction $_" }
is Plain.new(t => 4).t, 4, 'a supplied value wins over the type default';
is-deeply Plain.new(t => Int).t, Int, 'a supplied type object is kept';

class Tweaked { has $.t = 5; submethod TWEAK(:$!t = Whatever) {} }
for 1..2 { is-deeply Tweaked.new.t, Whatever, "TWEAK stores its type default, construction $_" }

class Outer { has $.t; submethod BUILD(:$!t = Str) {} }
class Inner is Outer { has $.u; submethod BUILD(:$!u = Rat) {} }
for 1..2 {
    my $i = Inner.new;
    is-deeply ($i.t, $i.u), (Str, Rat), "each class level has its own default, construction $_";
}

class Own { has $.v = 3 }
class HasOwn { has $.o; submethod BUILD(:$!o = Own) {} }
for 1..2 { ok HasOwn.new.o === Own, "a user class as the default, construction $_" }

# The type must fit the attribute.
class Typed { has Int $.n; submethod BUILD(:$!n = Int) {} }
for 1..2 { is-deeply Typed.new.n, Int, "a typed attribute takes its own type object, $_" }
class Misfit { has Int $.n; submethod BUILD(:$!n = Str) {} }
for 1..2 { dies-ok { Misfit.new }, "a type default of another type is refused, $_" }

# `:D` attributes.
class Def { has UInt:D $.d = 1; submethod BUILD(:$!d = 1) {} }
for 1..2 { is Def.new.d, 1, "a :D attribute takes its constant default, $_" }
is Def.new(d => 7).d, 7, 'a :D attribute takes a supplied value';
dies-ok { Def.new(d => -1) }, 'a value outside the subset is refused';
dies-ok { Def.new(d => UInt) }, 'a type object is refused by :D';
dies-ok { Def.new(d => Int) }, 'an undefined parent type is refused by :D';
is Def.new(d => 8).d, 8, 'a valid value still binds after the refusals';

class UndefD { has Int:D $.d = 1; submethod BUILD(:$!d = Int) {} }
dies-ok { UndefD.new }, 'a type default does not fit a :D attribute';
class UAttr { has Int:U $.u; submethod BUILD(:$!u = Int) {} }
is-deeply UAttr.new.u, Int, 'a :U attribute takes a type default';

# An ordinary method keeps its type default when types are declared between
# two calls from one site.
class Setter { has $.t; method set(:$!t = Num) { $!t } }
my $s = Setter.new;
my @seen;
for 1..4 -> $i { @seen.push: $s.set; EVAL "my class Between$i \{ \}; class Global$i \{ \}" }
is-deeply @seen, [Num, Num, Num, Num], 'a method with a type default, across new declarations';
my @built;
for 5..8 -> $i { @built.push: Plain.new.t; EVAL "class Global$i \{ \}" }
is-deeply @built, [Num, Num, Num, Num], 'BUILD with a type default, across new declarations';
