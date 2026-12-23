use Test;

# rakudo 2026.11 is the reference (#23159).

plan 90;

sub dies-with($code, $type, $message, $desc = $code) {
    try EVAL $code;
    my $error = $!;
    ok $error.defined && $error.^name.starts-with($type) && $error.message.contains($message), $desc
        or diag $error.defined ?? "{$error.^name}: {$error.message}" !! 'no error';
}

# --- a type object in a container has no elements yet
{
    my Int $x;
    is-deeply $x[0], Any, 'an element of an unassigned Int';
    is-deeply $x[3], Any, 'another one';
    is-deeply $x[0, 1], (Any, Any), 'a slice';
    is-deeply $x[0..2], (Any, Any, Any), 'a Range';
    is-deeply $x[^2], (Any, Any), 'an upto Range';
    is-deeply $x[0..*], (Any,), 'an endless Range stops at one item';
    is-deeply $x[2..*], (), 'or before it';
    is-deeply $x[*], (Int,), 'a Whatever lists the type';
    is-deeply $x[*-1], Any, 'a WhateverCode';
    is-deeply $x[*-1, 0], (Any, Any), 'one in a slice';
    is-deeply $x[], Int, 'a zen slice';
    is-deeply $x["1"], Any, 'a numeric string';
    is-deeply $x[1.5], Any, 'a Rat';
    my $i = 2;
    is-deeply $x[$i], Any, 'a variable index';
    my @i = 1, 2;
    is-deeply $x[@i], (Any, Any), 'an array of indices';
    is $x[0] // 5, 5, 'the element is undefined';
    throws-like { $x["a"] }, X::Str::Numeric, 'a string that is no number';
}
{
    for Str, List, Seq, Map, Array, Hash, Pair, Capture, Range, Set, Date, Exception -> $type {
        my $t = $type;
        is-deeply $t[1], Any, "an element of a variable holding {$type.^name}";
    }
}
{
    class Plain { }
    my Plain $p;
    is-deeply $p[0], Any, 'a class of the program';
    my @a = Int,;
    is-deeply @a[0][1], Any, 'an array element';
    is-deeply @a[7][0], Any, 'a missing one';
    my %h = a => Int;
    is-deeply %h<a>[0], Any, 'a hash value';
    class WithAttr { has Int $.x; method m { $!x[1] } }
    is-deeply WithAttr.new.m, Any, 'an attribute';
    class Counting { method AT-POS($i) { $i * 2 } }
    my $c = Counting;
    is $c[21], 42, "a class's own AT-POS";
    my $u;
    $u[1] = 5;
    is-deeply $u, [Any, 5], 'an element store puts an Array in an untyped variable';
}

# --- a type object no container holds is a list of one item
{
    is-deeply (Int)[0], Int, 'a parenthesized type';
    sub type-of() { Int }
    is-deeply type-of()[0], Int, "a call's result";
    throws-like { type-of()[1].sink }, X::OutOfRange, 'which has one item';
    sub first-of($v) { $v[0] }
    is-deeply first-of(Int), Int, 'a read-only parameter';
    sub second-of($v) { $v[1] }
    throws-like { second-of(Int).sink }, X::OutOfRange, 'and its second item';
    my $bound := Int;
    is-deeply $bound[0], Int, 'a bound type';
}

# --- a type object is no index
{
    for 'my $t = Int; $t[Int]', 'my $t = Array; $t[Int]', 'my $t = Seq; $t[Int]', 'my $u; $u[Any]',
        'my $s = Set; $s[Int]' -> $code {
        dies-with $code, 'X::AdHoc', 'type object';
    }
    throws-like { my Mu $m; $m[0] }, X::Multi::NoMatch, 'Mu has no subscript';
}

# --- a type NAME is parameterized
{
    is Array[Int].^name, 'Array[Int]', 'Array[Int]';
    is Hash[Int, Str].^name, 'Hash[Int,Str]', 'Hash[Int, Str]';
    is Set[Int].^name, 'Set[Int]', 'Set[Int]';
    is Callable[Int].^name, 'Callable[Int]', 'Callable[Int]';
    is-deeply Array[Int].new(1, 2)[1], 2, 'and used at once';
    my $t := Array[Int];
    is $t.^name, 'Array[Int]', 'and bound';
    constant Alias = Array;
    is Alias[Int].^name, 'Array[Int]', 'a constant names the type';
    constant Values = (4, 5, 6);
    is Values[1], 5, 'or a list';
    is Values[(0, 2)].join(','), '4,6', 'or slices it';
    role R[::T] { method t { T } }
    is R[Int].t, Int, 'a role';
    role L[@l] { method l { @l } }
    my $list = (1, 2);
    is-deeply L[$list].l, (1, 2), 'a role with a list';
    for <Int Str Seq List Map Range Slip Pair Date Any Mu Junction> -> $name {
        dies-with "$name\[Int]", 'X::NotParametric', "$name cannot be parameterized";
    }
    dies-with 'Int[0]', 'X::NotParametric', 'Int cannot be parameterized';
    dies-with 'sub f(Seq[Int] $x) { }', 'X::NotParametric', 'Seq cannot be parameterized';
}

my @types = Int, Str;
is Parameter.new(:type(@types[0])).type.^name, "Int", "Parameter.new reads the type an element holds";

class Me {
    method first-of-self { self[0] }
    method first-of-class { ::?CLASS[0] }
}
is Me.first-of-self.^name, 'Me', '`self[0]` in a type object method is the type object';
is Me.first-of-class.^name, 'Me', 'and so is `::?CLASS[0]`';
is ::('Me')[0].^name, 'Me', 'a type looked up by name is a value';
sub raw-first(\x) { x[0] }
is raw-first(Int).^name, 'Int', 'a sigilless parameter is a value';
sub raw-second(\x) { x[1] }
throws-like { raw-second(Int).sink }, X::OutOfRange, 'which has one item, too';
my \term = Str;
is term[0].^name, 'Str', 'a sigilless term is a value';

is Array.[0].^name, 'Array', 'a dotted subscript on a type name reads an element';
throws-like { Array.[Int] }, Exception, message => /'type object'/, 'and takes no type argument';
throws-like { Mu.[0] }, X::Multi::NoMatch, 'which Mu does not have';
throws-like 'Any[0]', X::NotParametric, 'Any cannot be parameterized by an index';
throws-like 'Any[1..3]', X::NotParametric, 'nor by a range';
is EVAL(Q<Array.[0]>.AST).^name, 'Array', 'the tree of a dotted subscript reads an element';
like Q<Array.[0]>.AST.raku, /ApplyPostfix/, 'and is a postfix';

# `.map` compiles its block a second time, inline: a term that names a type in
# the program names it there, too.
{
    use NativeCall;
    my @types = int16, int32;
    is @types.map({ Pointer[$_].^name }).join(' '),
        'NativeCall::Types::Pointer[int16] NativeCall::Types::Pointer[int32]',
        'an imported type is parameterized in a .map block';
    is @types.map(-> $t { my &f = { Pointer[$t].^name }; f() }).tail,
        'NativeCall::Types::Pointer[int32]', 'and in a closure of one';
    constant A = Array;
    is (Int,).map({ A[$_].^name }).head, 'Array[Int]', 'a constant of a type is, too';
}
