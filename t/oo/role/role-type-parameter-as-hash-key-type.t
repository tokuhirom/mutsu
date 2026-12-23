use Test;

# A role's type parameter names the key type of a hash, as it does an element
# type (#23404).

plan 19;

role Attr[::T] {
    has %.h{T} is rw;
    method store($k, $v) { %!h{$k} = $v; self }
}
class AttrInt does Attr[Int] { }
class AttrStr does Attr[Str] { }

is AttrInt.new.h.keyof, Int, 'the key type of an attribute';
is AttrStr.new.h.keyof, Str, 'another class has its own';
is AttrInt.new.store(3, 4).h.keys[0].^name, 'Int', 'a store in the role keeps the key';
dies-ok { AttrInt.new.store('a', 1) }, 'and refuses one of another type';
is AttrInt.new(h => (1 => 2,)).h{1}, 2, 'a constructor argument';
{
    my $o = AttrInt.new;
    $o.h = 5 => 6;
    is $o.h{5}, 6, 'an assignment';
    is $o.h.keyof, Int, 'keeps the key type';
}

role Init[::T] { has %.h{T} = 1 => 2 }
class InitInt does Init[Int] { }
is InitInt.new.h{1}, 2, 'an initializer';

role Two[::K, ::V] { has V %.h{K} }
class TwoTypes does Two[Int, Str] { }
is TwoTypes.new.h.keyof, Int, 'a key type beside an element type';
is TwoTypes.new.h.of, Str, 'the element type';
is Two[Str, Int].new.h.keyof, Str, 'a role that is punned';

role Local[::T] {
    method key { my %l{T}; %l{1} = 2; %l.keyof }
    method definite { my %l{T:D}; %l.keyof }
    method both { my T %l{T}; %l }
    method nested { my %l{Array[T]}; %l.keyof }
}
class LocalInt does Local[Int] { }
is LocalInt.new.key, Int, 'a variable of a method';
is LocalInt.new.definite.^name, 'Int:D', 'with a smiley';
is LocalInt.new.both.keyof, Int, 'with an element type: the key type';
is LocalInt.new.both.of, Int, 'and the element type';
is LocalInt.new.nested.^name, 'Array[Int]', 'inside a parameterization';

sub captured(::T $x) { my %l{T}; %l{$x} = 1; %l.keyof }
is captured(3), Int, 'a type captured by a signature';
is captured('a'), Str, 'on each call';

role Coerces[::T] { has T() $.v }
class CoercesInt does Coerces[Int] { }
isa-ok CoercesInt.new(v => '3').v, Int, 'a coercion into the parameter';
