use Test;

# A method whose body only forwards an attribute, a parameter or an accessor
# (`method Str { $!text }`) runs as a method kernel. Whatever the kernel
# cannot read as a plain value must come out as the ordinary call returns it,
# and a store must be seen by the next call.

plan 14;

class P { has $.v }

class F {
    has Str $.text is rw;
    has $.any is rw;
    has @.list;
    has $.p is rw;
    method Str () { $!text }
    method raw () { $!any }
    method lst () { @!list }
    method id ($x) { $x }
    method pv () { $!p.v }
    method acc () { $.text }
}

my $f = F.new(text => "abc", any => 1, list => [1, 2], p => P.new(v => 7));
my @r;
for ^300 { @r.push: ($f.Str, $f.raw, $f.id(3), $f.pv, $f.acc) }
is-deeply @r[*-1], ("abc", 1, 3, 7, "abc"), 'hot forwarders';

$f.text = "xyz";
is-deeply $f.Str, "xyz", 'an attribute store is seen';
$f.text = Str;
is-deeply $f.Str, Str, 'an unset Str attribute forwards its type object';
is-deeply $f.acc, Str, 'through the accessor too';

$f.any = 1.5;
is-deeply $f.raw, 1.5, 'a Rat forwards';
$f.any = True;
is-deeply $f.raw, True, 'a Bool forwards';
$f.any = [1, 2];
is $f.raw.elems, 2, 'an Array forwards';
$f.any = Nil;
is-deeply $f.raw, Any, 'a Nil store leaves the attribute default';
$f.any = P;
is-deeply $f.raw, P, 'a user type object forwards';

is-deeply $f.lst, [1, 2], 'an array attribute';
is-deeply $f.id("s"), "s", 'a parameter forwards';
is-deeply $f.id(2.5e0), 2.5e0, 'a Num parameter forwards';
my $c = $f.raw;
$c = 5;
is-deeply $f.raw, P, 'the result is not the attribute container';
is-deeply $f.pv, 7, 'an accessor on an attribute';
