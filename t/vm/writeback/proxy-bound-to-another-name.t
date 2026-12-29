use Test;

# A Proxy that a second variable, the topic, an attribute or a parameter is
# bound to is still the container: a store runs STORE, a read FETCH (#25451).

plan 34;

my $h = 1;
my $v := Proxy.new(FETCH => { $h }, STORE => -> $, $n { $h = $n * 2 });

{
    my $g := $v;
    $h = 1; is ($g = 4), 8, 'an assignment answers the Proxy';
    is $h, 8, '... and stores';
    $h = 1; $g++; is $h, 4, '$g++';
    is ++$g, 10, '++$g answers the Proxy';
    is $g--, 10, '$g-- answers the old value';
    is $h, 18, '... and stores';
    $h = 1; { $g++ }; is $h, 4, 'in a block';
    $h = 1; my $c = { $g++ }; $c(); $c(); is $h, 10, 'in a closure';
    $h = 1; $g += 2; is $h, 6, '$g += 2';
    my $k := $g;
    $h = 1; $k++; $g++; is $h, 10, 'two names';
}
{
    my \g = $v;
    $h = 1; g++; is $h, 4, 'a sigilless name';
}
{
    $_ := $v;
    $h = 1; is ($_ = 4), 8, 'the topic: $_ = 4';
    $h = 1; $_++; is $h, 4, '... $_++';
    $h = 1; $_ += 1; is $h, 4, '... $_ += 1';
    $h = 1; is ($_ += 4), 10, '... which answers the Proxy';
    $_ := my $;
    $h = 1; $v andthen $_ = 9; is $h, 18, '$v andthen $_ = 9';
    $h = 1; ($v, 1).first = 9; is $h, 18, 'an item of a List: first';
    $h = 1; (1, $v).tail = 9; is $h, 18, '... tail';
    my @a = 1, 2;
    @a[0] := $v;
    $h = 1; @a.head = 9; is $h, 18, 'an element of an Array: head';
}

class D {
    has $.y is rw;
    method b(\v) { $!y := v; self }
    method c { $!y++; self }
}
{
    my $d = D.new.b($v);
    $h = 1; $d.c; is $h, 4, 'an attribute: $!y++';
    $h = 1; $d.y++; is $h, 4, '... $d.y++';
    $h = 1; ++$d.y; is $h, 4, '... ++$d.y';
    $h = 1; $d.y = 4; is $h, 8, '... $d.y = 4';
    $h = 1; $d.y += 1; is $h, 4, '... $d.y += 1';
}
{
    class E { has $.y; submethod BUILD(:$y is raw) { $!y := $y }; method s { $!y = 9 } }
    $h = 1; E.new(y => $v).s; is $h, 18, 'BUILD(:$y is raw) binds the Proxy';
    class F { has $.y; submethod TWEAK(:$y is raw) { $y = 7 } }
    $h = 1; my $f = F.new(y => $v); is $h, 14, 'TWEAK(:$y is raw) too';
    is $f.y, 1, '... and the attribute holds the value';
    class G { has $.y; submethod BUILD(:$!y) { }; method s { $!y = 9 } }
    $h = 1; my $g = G.new(y => $v); $h = 5; is $g.y, 1, 'BUILD(:$!y) assigns the value';
    $g.s; is $h, 5, '... which is no longer the Proxy';
}
{
    multi g(Int $x is rw) { $x = 3; 'Int' }
    multi g($x is rw) { $x = 8; 'Any' }
    $h = 1; is g($v), 'Int', 'a multi sub is chosen by the FETCHed value';
    is $h, 6, '... and writes the Proxy';
    multi r(Str $x is raw) { 'Str' }
    multi r(Int $x is raw) { 'Int' }
    is r($v), 'Int', '... with raw parameters';
    class K { multi method g(Int $x is rw) { $x = 3; 'Int' }; multi method g($x is rw) { 'Any' } }
    $h = 1; is K.g($v), 'Int', 'a multi method too';
    is $h, 6, '... and writes the Proxy';
}
