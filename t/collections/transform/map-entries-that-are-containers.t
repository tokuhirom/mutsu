use Test;

# An entry of a Map is what its Pair held: `Map.new((a => $x))` keeps the
# container of `$x`, and a store into the entry writes the variable. A bare
# value refuses the store.

# Run CODE, and compare what it says and what it dies with.
sub row(Str $code, Str $said, Str $died) {
    my @lines;
    my $error = '';
    {
        my $*OUT = class { method print(*@s) { @lines.push(@s.join); True }; method flush { } }.new;
        EVAL $code;
        CATCH { default { $error = .message.lines[0] // '' } }
    }
    is-deeply (@lines.join.chomp, $error), ($said, $died), $code;
}

plan 140;

row 'my $x = 1; my $m = Map.new((a => $x)); $m<a> = 3; say $x, $m', '3Map.new((a => 3))', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m<a> += 3; say $x', '4', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m<a>++; say $x', '2', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m<a b> = 3, 4; say $x', '', 'Cannot add key \'b\' to an immutable Map';
row 'my $x = 1; my $m = Map.new((a => $x)); $m<b> = 3; say $x', '', 'Cannot add key \'b\' to an immutable Map';
row 'my $x = 1; my $m = Map.new((a => $x)); $m<a>:delete; say $x', '', 'Can not remove values from a Map';
row 'my $x = 1; my $m = Map.new((a => $x)); $m<a> := 3; say $x', '', 'Cannot bind to Map';
row 'my $x = 1; my $m = Map.new((a => $x)); my $r := $m<a>; $r = 3; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); sub f($r is rw) { $r = 3 }; f($m<a>); say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $_ = 3 for $m.values; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $_ = 3 for $m<a>; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); .value = 3 for $m.pairs; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); .value = 3 for $m.list; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); for $m.kv -> $k, $v is rw { $v = 3 }; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m>>++; say $x', '2', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m.values.map({ $_ = 3 }).eager; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); say $m.values[0].VAR.^name; say $m.pairs[0].value.VAR.^name', 'Scalar
Scalar', '';
row 'my $x = 1; my %h is Map = a => $x; %h<a> = 3; say $x', '3', '';
row 'my $x = 1; my %h is Map = a => $x; %h<a>++; say $x, %h', '2Map.new((a => 2))', '';
row 'my $x = 1; my %h is Map = (a => $x, b => 2); $x = 4; say %h.sort; %h<b> = 1', '(a => 4 b => 2)', 'Cannot change key \'b\' in an immutable Map';
row 'my $x = 1; my %h := Map.new((a => $x)); %h<a> = 3; say $x', '3', '';
row 'my $x = 1; my %h := Map.new((a => $x)); %h<a>++; say $x', '2', '';
row 'my $x = 1; my %h := Map.new((a => $x)); %h{\'a\'} = 3; say $x', '3', '';
row 'my $x = 1; my %h := Map.new((a => $x)); sub f { %h<a> = 3 }; f; say $x', '3', '';
row 'my $x = 1; class C { has $.m }; my $c = C.new(m => Map.new((a => $x))); $c.m<a> = 3; say $x', '3', '';
row 'my $x = 1; my @l = Map.new((a => $x)),; @l[0]<a> = 3; say $x', '3', '';
row 'my @v = 1, 2; my $m = Map.new((a => @v)); $m<a>[0] = 9; say @v; $m<a> = 3', '[9 2]', 'Cannot change key \'a\' in an immutable Map';
row 'my @v = 1, 2; my $m = Map.new((a => @v)); $m<a> = 3, 4; say @v', '', 'Cannot change key \'a\' in an immutable Map';
row 'my $m = Map.new((a => 1)); my $r := $m<a>; $r = 3', '', 'Cannot assign to an immutable value';
row 'my Int $x = 1; my $m = Map.new((a => $x)); $m<a> = "s"', '', 'Type check failed in assignment to $x; expected Int but got Str ("s")';
row 'my $x = 1; my $m = Map.new((a => $x)); $m.AT-KEY("a") = 3; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m.ASSIGN-KEY("a", 3); say $x', '3', '';
row 'my $x = 1; my $m = Map.new("a" => $x); $m<a> = 3; say $x', '3', '';
row 'my $x = 1; my $m = %(a => $x).Map; $m<a> = 3; say $x', '', 'Cannot change key \'a\' in an immutable Map';
row 'my $x = 1; my $m = (a => $x).Map; $m<a> = 3; say $x', '3', '';
row 'my %h = a => 1; my $m = Map.new(%h); $m<a> = 3; say %h', '{a => 3}', '';
row 'my %h = a => 1; my $m = %h.Map; $m<a> = 3; say %h', '', 'Cannot change key \'a\' in an immutable Map';
row 'my Int $x = 1; my $m = Map.new((a => $x)); $m<a> = 5; say $x', '5', '';
row 'my $x = 1; my $m = Map.new((a => $x)); say $m<a>.VAR.^name', 'Scalar', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m<a>.=succ; say $x', '2', '';
row 'my $x = 1; my $m = Map.new((a => $x)); ($m<a>, my $z) = 3, 4; say $x', '3', '';
row 'my $x = 1; my $y = 2; my $m = Map.new((a => $x, b => $y)); $m<a b> = 3, 4; say $x, $y', '34', '';
row 'my $x = 1; my $y = 2; my $m = Map.new((a => $x, b => $y)); $m<a b> = 3; say $x, $y', '3(Any)', '';
row 'my $x = 1; my $y = 2; my $m = Map.new((a => $x, b => $y)); $m<a b> »+=» 3; say $x, $y', '45', '';
row 'my $x = 1; my $m = Map.new((a => $x, b => 2)); $m<a b> = 3, 4; say $x', '', 'Cannot change key \'b\' in an immutable Map';
row 'my $x = 1; my %h is Map = a => $x; say %h<a>.VAR.^name; $x = 5; say %h', 'Scalar
Map.new((a => 5))', '';
row 'my $x = 1; my %h is Map = a => $x, b => $x; %h<b> = 5; say %h.sort', '(a => 5 b => 5)', '';
row 'my $x = 1; my %h is Map = a => 1; %h<a> = 5', '', 'Cannot change key \'a\' in an immutable Map';
row 'my %z = a => 1; my %h is Map = %z; %h<a> = 5; say %z', '{a => 5}', '';
row 'my %z = a => 1; my %h is Map = %z; %z<a> = 5; say %h', 'Map.new((a => 5))', '';
row 'my %z = a => 1; my %h := %z.Map; %h<a> = 5; say %z', '', 'Cannot change key \'a\' in an immutable Map';
row 'my %z = a => 1; my %h := Map.new(%z); %z<a> = 5; say %h', 'Map.new((a => 5))', '';
row 'my %z = a => 1; my %h := Map.new(%z.pairs); %z<a> = 5; say %h', 'Map.new((a => 5))', '';
row 'my @z = 1, 2; my %h := Map.new((a => @z[0])); @z[0] = 5; say %h; %h<a> = 7; say @z', 'Map.new((a => 5))
[7 2]', '';
row 'my @z = 1, 2; my %h := (a => @z[0]).Map; @z[0] = 5; say %h', 'Map.new((a => 5))', '';
row 'my @z = 1, 2; my %h := (a => @z[0], b => 1).Map; @z[0] = 5; say %h.sort', '(a => 5 b => 1)', '';
row 'my $x = 1; class M is Map {}; my $m = M.new((a => $x)); $m<a> = 3; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); my %c = $m; %c<a> = 3; say $x', '1', '';
row 'my $x = 1; my $m = Map.new((a => $x)); my %c = $m.pairs; $x = 3; say %c', '{a => 1}', '';
row 'my $x = 1; my $m = Map.new((a => $x)); my $n = $m.clone; $n<a> = 3; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); my $n = Map.new($m); $n<a> = 3; say $x', '', 'Odd number of elements found where hash initializer expected:';
row 'my $x = 1; my $m = Map.new((a => $x)); my $n = $m.Hash; $n<a> = 3; say $x', '1', '';
row 'my $x = 1; my $m = Map.new((a => $x)); my @v = $m.values; @v[0] = 3; say $x', '1', '';
row 'my $x = 1; my $m = Map.new((a => $x)); say $m.raku, $m.gist, $m.Str, $m.kv.raku, $m.invert.raku', '$(Map.new((:a(1))))Map.new((a => 1))a	1("a", 1).Seq(1 => "a",).Seq', '';
row 'my $x = 1; my $m = Map.new((a => $x)); for $m.kv { $_ = 3 }', '', 'Cannot assign to an immutable value';
row 'my $x = 1; my $m = Map.new((a => $x)); for $m.antipairs { say .key.VAR.^name; $x = 4; .say }', 'Int
1 => a', '';
row 'my $x = 1; my $m = Map.new((a => $x)); sub f(*%h) { %h<a> = 3 }; f(|$m); say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); sub f(:$a! is rw) { $a = 3 }; f(|$m); say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m<a>[0] = 3; say $x', '3', '';
row 'my $x = [1]; my $m = Map.new((a => $x)); $m<a>[0] = 3; $m<a> = 4; say $x', '4', '';
row 'my $x; my $m = Map.new((a => $x)); $m<a><b> = 3; say $x', '{b => 3}', '';
row 'my $x = 1; my $m = Map.new((a => $x)); temp $m<a> = 3; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); my $s = 0; for $m.values { $s += $_ }; say $s', '1', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m.values[0] = 3; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m.pairs[0].value = 3; say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => 1)); .value = 3 for $m.pairs', '', 'Cannot modify an immutable Int (1)';
row 'my $x = 1; my $m = Map.new((a => 1)); $_ = 3 for $m.values', '', 'Cannot assign to an immutable value';
row 'my $x = 1; my $m = Map.new((a => 1)); $m<a> = 3', '', 'Cannot change key \'a\' in an immutable Map';
row 'my $x = 1; my $m = Map.new((a => 1)); $m<a> += 3', '', 'Cannot modify an immutable Int (1)';
row 'my $x = 1; my $y = 2; my $m = Map.new((a => $x, b => 5)); $_++ for $m.values.grep(* < 3); say $x', '2', '';
row 'sub f(*%h) { my $m = Map.new(%h); $m<a> = 3; say %h }; my $x = 1; f(a => $x); say $x', '{a => 3}
3', '';
row 'sub f(*%h) { my $m = %h.Map; $m<a> = 3; say %h }; my $x = 1; f(a => $x); say $x', '', 'Cannot change key \'a\' in an immutable Map';
row 'my $x = 1; my $c = \\(:$x); my $m = $c.hash; $m<x> = 3; say $x', '3', '';
row 'my $x = 1; my $c = \\(:$x); my $m = $c.Map; $m<x> = 3; say $x', '', 'Odd number of elements found where hash initializer expected:';
row 'my $m = Map.new((a => [1,2])); my $h = $m.Hash; $h<a> = 5; $h<b> = 6; say $m, $h; say Map.new((a => (1,2))).Hash.raku', 'Map.new((a => [1 2])){a => 5, b => 6}
{:a($(1, 2))}', '';
row 'my $x = 1; my %h is Map = a => $x; my %g = %h; %g<a> = 5; say $x; my %k = %h.Hash; %k<a> = 6; say $x', '1
1', '';
row 'my $x = [1,2]; my %h is Map = a => $x; say %h.raku; for %h<a> { .say }', 'Map.new((:a($[1, 2])))
[1 2]', '';
row 'my %z = a => (1,2); my %h is Map = %z; say %h.raku', 'Map.new((:a($(1, 2))))', '';
row 'my %h is Map = <a b c d>; say %h.sort; %h<a> = 4', '(a => b c => d)', 'Cannot change key \'a\' in an immutable Map';
row 'my $h = {a => 1}; my %h is Map = |$h, b => 2; $h<a> = 2; say %h.sort', '(a => 2 b => 2)', '';
row 'my $h = {a => 1}; my %h is Map = %$h, b => 2; $h<a> = 2; say %h.sort', '(a => 2 b => 2)', '';
row 'my %h is Map = (^3).map({ $_ => $_ }); say %h.sort; %h<1> = 4', '(0 => 0 1 => 1 2 => 2)', 'Cannot change key \'1\' in an immutable Map';
row 'my $x = 1; for ^2 { my %h is Map = a => $x; %h<a>++ }; say $x', '3', '';
row 'my $x = 1; sub f { my %h is Map = a => $x; %h<a>++; %h }; f; say f()', 'Map.new((a => 3))', '';
row 'my %h is Map = a => 1; my %g = %h; %g<a>++; say %g, %h', '{a => 2}Map.new((a => 1))', '';
row 'sub f(%h) { %h<a> = 3 }; my $x = 1; f(Map.new((a => $x))); say $x', '3', '';
row 'sub f(%h) { %h<a> = 3 }; my $x = 1; f((a => $x).Map); say $x', '3', '';
row 'my $x = 1; my $m = Map.new((a => $x)); say $m.Set, $m.Bag, $m.sort, $m.max; say $m<a>:exists, $m<a>:kv, $m<a>:p; $m<a>:p.value = 4; say $x', 'Set(a)Bag(a)(a => 1)a => 1
True(a 1)a => 1
4', '';
row 'my $x = 1; my $m = Map.new((a => $x)); my @a = $m.pairs; @a[0].value = 5; say $x', '5', '';
row 'my $x = 1; my $m = Map.new((a => $x)); .[1] = 5 for $m.kv.rotor(2); say $x', '5', '';
row 'my $x = 1; my $m = Map.new((a => $x)); my ($p) = $m.values; $p = 5; say $x', '1', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m.map({ .value = 5 }).eager; say $x', '5', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m.kv.map(-> $k, $v is rw { $v = 5 }).eager; say $x', '5', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m.deepmap({ $_ = 5 }); say $x', '5', '';
row 'my $x = 1; my $m = Map.new((a => $x)); given $m<a> { $_ = 5 }; say $x', '5', '';
row 'my $x = 1; my $m = Map.new((a => $x)); with $m<a> { $_ = 5 }; say $x', '5', '';
row 'my $x = 1; my $m = Map.new((a => $x, b => 2)); say ($m<a b> = 3, 4)', '', 'Cannot change key \'b\' in an immutable Map';
row 'my $x = 1; my $m = Map.new((a => $x)); $m<a> = Nil; say $x', '(Any)', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m<a> = 1, 2; say $x', '(1 2)', '';
row 'my $x = 1; my $m = Map.new((a => $x)); $m<a> = (1, 2); say $x.raku, $m.raku', '$(1, 2)$(Map.new((:a($(1, 2)))))', '';
row 'my Int $x = 1; my @l = Map.new((a => $x)),; @l[0]<a> = "s"; say $x', '', 'Type check failed in assignment to $x; expected Int but got Str ("s")';
row 'my Int $x = 1; my %l = q => Map.new((a => $x)); %l<q><b> = 3; say $x', '', 'Cannot add key \'b\' to an immutable Map';
row 'my $x=1;my $m=Map.new((a=>$x)); $m.list[0].value=3; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); .value=3 for $m.List; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); .value=3 for $m.pairs; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); .value=3 for @($m); say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); .value=3 for $m.sort; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); .value=3 for $m.head(1); say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); .value=3 for %$m; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); $m.list.map({.value=3}).eager; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); $m.pairs.map({.value=3}).eager; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); $m.grep({.value=3}).eager; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); $m.first({.value=3}); say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); $m.List[0].value=3; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); my %g := $m; %g.map({.value=3}).eager; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); my %g := $m; .value=3 for %g; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); $m.map(-> $p {$p.value=3}).eager; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); .value=3 for $m.Seq; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); .value=3 for $m.head; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); my @l=$m.list; @l[0].value=3; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); .value=3 for $m.reverse; say $x', '3', '';
row 'my $x=1;my $m=Map.new((a=>$x)); .value=3 for $m.rotor(1)>>[0]; say $x', '3', '';

# A slice stores in order: what comes before the entry that refuses is kept.
{
    my $x = 0;
    my $m := (a => $x, b => 3).Map;
    dies-ok { $m<a b> = 1, 2 }, 'the second key of a slice refuses';
    is $x, 1, 'the first was stored';
    $x = 0;
    dies-ok { $m<b a> = 1, 2 }, 'the first key refuses';
    is $x, 0, 'nothing was stored';
    my $y = 2;
    my $n := (a => $x, b => $y).Map;
    $n<a b> = $n<b a>;
    is-deeply ($x, $y), (2, 0), 'a swap reads all values first';
}

# `is Map` of an object hash, of a Map and of a hash with a `Nil`.
{
    my %h{Int} = 1 => 1, 2 => 2;
    my %m is Map = %h;
    %h{1} = 9;
    is %m<1>, 9, 'a Map of an object hash holds its elements';
    my %k is Map = %m;
    %h{1}++;
    is %k<1>, 10, 'so does a Map of that Map';
    my %b is Map = a => Nil;
    my %c is Map = %b;
    ok %c<a> =:= Nil, 'a Nil stays Nil';
}
