use Test;

# A sub whose body mentions `callframe` (or `CALLER::`) is called with a full
# frame rather than the short one most subs get. What the call does must not
# depend on that. `$*NEVER` keeps `callframe` from running.
plan 53;

my $*NEVER = False;

# Nil through an alias restores the caller's variable's own default.
sub nil-rw($p is rw)   { callframe if $*NEVER; $p = Nil }
sub nil-raw($p is raw) { callframe if $*NEVER; $p = Nil }
sub nil-term(\p)       { callframe if $*NEVER; p = Nil }
{
    my $a is default(7) = 1; nil-rw($a);   is $a, 7, 'is rw: the default value';
    my $b is default(8) = 1; nil-raw($b);  is $b, 8, 'is raw: the default value';
    my $c is default(9) = 1; nil-term($c); is $c, 9, 'sigilless: the default value';
    $c = 3; nil-term($c); is $c, 9, '... and on a second call';
    my Int $d = 1; nil-rw($d);   ok $d === Int, 'is rw: the type object';
    my Int $e = 1; nil-term($e); ok $e === Int, 'sigilless: the type object';
    my $f = 1; nil-term($f); ok $f === Any, 'sigilless: Any for an untyped variable';
    my $p is default(5) = 1; nil-rw($p); is $p, 5, "a variable named as the parameter";
}
sub outer-default { my $x is default('own') = 1; nil-rw($x); $x }
is outer-default(), 'own', 'the default of a variable of a sub';

# A read-only topic is no container.
sub set-term(\x, $v)    { callframe if $*NEVER; x = $v }
sub set-rw($x is rw)    { callframe if $*NEVER; $x = 'w' }
sub set-raw($x is raw)  { callframe if $*NEVER; $x = 'w' }
{
    for 1 { try set-term($_, 2); ok $!.defined, 'sigilless refuses a read-only topic' }
    for 1 { try set-rw($_);      ok $!.defined, 'is rw refuses a read-only topic' }
    for 1 { try set-raw($_);     ok $!.defined, 'is raw refuses a read-only topic' }
    my @a = 1, 2;
    set-term($_, 5) for @a;
    is @a, (5, 5), 'sigilless writes the elements of an array';
    my $i = 5; set-term($i, 6); is $i, 6, 'sigilless writes a variable';
    my @b = 1, 2; my $w = 0;
    for (@b, 5).flat { try { set-term($_, 'w'); $w++ } }
    is "$w|@b[]", '2|w w', 'elements are writable and the bare value is not';
}

# A routine called by its qualified name.
package R {
    our sub a($v) { callframe if $*NEVER; -> $x { return $x }($v); 'none' }
    our sub b($v) { callframe if $*NEVER; if $v -> $x { return $x }; 'none' }
}
is R::a(8), 8, 'a pointy block returns from the qualified call';
is R::a(9), 9, '... and again';
is R::b(3), 3, 'an if block returns from the qualified call';
package P {
    our sub tick($x) { callframe if $*NEVER; state $n = 0; $n += $x; $n }
    our sub local() { tick(1) }
}
is (P::tick(1), P::tick(1), P::local(), P::local(), P::tick(1)).join(' '), '1 2 3 4 5',
    'one state, by either spelling';
module Inner {
    our proto k(|) {*}
    multi k(Int $x)     { callframe if $*NEVER; 'int:' ~ callsame() }
    multi k(Numeric $x) { callframe if $*NEVER; 'num' }
    our sub from-inside { k(3) }
}
is Inner::k(3), 'int:num', 'callsame in a qualified multi';
is Inner::k(3e0), 'num', 'another candidate';
is Inner::k(4), 'int:num', 'callsame again';
is Inner::from-inside(), 'int:num', 'callsame from its own package';

# A native parameter takes no type object.
sub str-param(str $s) { callframe if $*NEVER; $s }
sub int-param(int $s) { callframe if $*NEVER; $s }
sub num-param(num $s) { callframe if $*NEVER; $s }
dies-ok { str-param(Str) }, 'str refuses Str';
dies-ok { int-param(Int) }, 'int refuses Int';
dies-ok { num-param(Num) }, 'num refuses Num';
is str-param('a'), 'a', 'str takes a string';
is num-param(1e0), 1e0, 'num takes a number';
multi native-or-not(str $x) { callframe if $*NEVER; 'native' }
multi native-or-not($x)     { callframe if $*NEVER; 'other' }
is native-or-not(Str), 'other', 'a multi passes the native candidate by';

# A sub named as a core routine that takes a junction whole.
sub one($x) { callframe if $*NEVER; $x + 1 }
sub whole(Mu $x) { callframe if $*NEVER; $x.^name }
sub is-plain($x) { callframe if $*NEVER; $x + 1 }
{
    my $j = one(1|2);
    isa-ok $j, Junction, 'a junction threads over a sub named one';
    ok $j == 2, '... with each value';
    nok $j == 1, '... and no other';
    is whole(1|2), 'Junction', 'a Mu parameter takes it whole';
    ok is-plain(1|2) == 3, 'any other name threads';
    is one(4), 5, 'and a plain argument is passed as it is';
    ok (one(1|2) == 3), 'after a plain call as well';
}
ok any(1, 2) == 2, 'the core junction routines still build junctions';
ok all(1|2, 1) == 1, '... from junctions too';

# Binding the parameter again leaves the caller's variable alone, also when that
# variable shares a binding with a closure.
sub rebind-rw($p is rw)      { callframe if $*NEVER; $p := 5; $p }
sub write-rw($p is rw)       { callframe if $*NEVER; $p = 6 }
{
    my $x = 1;
    my &r = { $x };
    is rebind-rw($x), 5, 'is rw: the parameter is bound again';
    is $x, 1, '... and the variable is not';
    write-rw($x);
    is "$x {r()}", '6 6', 'an assignment still reaches both';
    $x := 9;
    is r(), 9, 'the closure follows the variable';
}

# A routine of native return type answers the unboxed value of a variable.
{
    sub tail($p --> int)     { callframe if $*NEVER; $p }
    sub explicit($p --> int) { callframe if $*NEVER; return $p }
    is tail(True).raku, '1', 'a Bool in a parameter becomes its number';
    is tail(<3>).raku, '3', 'an allomorph loses its string';
    is explicit(True).raku, '1', 'also in an explicit return';
    my $outer = True;
    sub no-params(--> int) { callframe if $*NEVER; $outer }
    is no-params().raku, '1', 'and without parameters';
    sub container(--> int) is rw { callframe if $*NEVER; $outer }
    container() = False;
    is $outer.raku, 'Bool::False', 'an `is rw` routine hands back the variable';
    my &anon = sub ($p --> int) { callframe if $*NEVER; $p };
    is anon(True).raku, '1', 'an anonymous sub unboxes too';
    my &short = sub ($p --> int) { $p };
    is short(True).raku, '1', '... also in a short frame';
}

# The default of an `@` or `%` parameter is bound without its item.
{
    sub hash-default(%h = ${a => 1}) { callframe if $*NEVER; %h.raku }
    is hash-default(), '{:a(1)}', 'an itemized Hash as default';
    my $held = {a => 1};
    sub named(:%h = $held) { callframe if $*NEVER; %h.raku }
    is named(), '{:a(1)}', 'a Hash held by a variable, for a named parameter';
    my &pointy = -> %h = ${a => 1} { %h.raku };
    is pointy(), '{:a(1)}', 'in a block';
    my $map = (a => 1).Map;
    sub map-default(%h = $map) { callframe if $*NEVER; %h.raku }
    is map-default(), 'Map.new((:a(1)))', 'a Map';
}
