use Test;

# ADR-18342 amendment 1 (closes divergence C17): `Str.AST` runs a nested
# `BEGIN` that reaches variables while it parses, as rakudo does. It reads an
# enclosing scope's `my` variable at its BEGIN-time value, a parameter as its
# type object and a caller variable the unit does not shadow; what it writes
# becomes the variable's static value. Checked against rakudo.

plan 13;

my @*L;

Q[my $x = 5; { BEGIN @*L.push("x=" ~ ($x // "undef")) }].AST;
is-deeply @*L, ["x=undef"], 'an enclosing variable holds its BEGIN-time value during .AST';

@*L = ();
my $static = Q[{ my $v; @*L.push("before=" ~ ($v // "undef")); BEGIN $v = 5; @*L.push("after=" ~ $v) }].AST;
is-deeply @*L, [], 'the block itself does not run during .AST';
$static.EVAL;
is-deeply @*L, ["before=5", "after=5"], 'what it wrote is the static value, from the scope entry on';

@*L = ();
Q[sub g { my $w; BEGIN $w = 6; $w++; $w }; @*L.push(g()); @*L.push(g())].AST.EVAL;
is-deeply @*L, [7, 7], 'each entry starts from the static value';

@*L = ();
Q[my $t; { BEGIN $t = 7 }; @*L.push("t=" ~ $t)].AST.EVAL;
is-deeply @*L, ["t=7"], 'a nested BEGIN writes a top-level variable';

@*L = ();
Q[my $n; { BEGIN $n = 1 }; { BEGIN @*L.push("n=" ~ $n) }].AST;
is-deeply @*L, ["n=1"], 'a later BEGIN reads what an earlier one left';

@*L = ();
Q[sub h { my @a; BEGIN @a.push(1); @a.push(2); @a.elems }; @*L.push(h()); @*L.push(h())].AST.EVAL;
is-deeply @*L, [2, 3], "an array's static value is one container";

@*L = ();
Q[sub f($p) { BEGIN @*L.push("p=" ~ $p.raku) }].AST;
Q[sub f3(Int $p) { BEGIN @*L.push("p3=" ~ $p.raku) }].AST;
Q[-> Str $q { BEGIN @*L.push("q=" ~ $q.raku) }].AST;
is-deeply @*L, ["p=Any", "p3=Int", "q=Str"], 'a parameter reads as its type object';

@*L = ();
Q[my $p = 1; class K { method m(Str $p) { BEGIN @*L.push("m=" ~ $p.raku) } }].AST;
is-deeply @*L, ["m=Str"], 'a parameter shadows an outer variable of the same name';

my $caller = "caller";
@*L = ();
Q[{ BEGIN @*L.push("c=" ~ $caller) }].AST;
is-deeply @*L, ["c=caller"], 'a nested BEGIN reads a caller variable';

@*L = ();
Q[{ my $caller; BEGIN @*L.push("s=" ~ ($caller // "undef")) }].AST;
is-deeply @*L, ["s=undef"], '... unless the unit declares one of that name around it';

@*L = ();
my $once = Q[{ BEGIN @*L.push("once") }].AST;
$once.EVAL;
is-deeply @*L, ["once"], 'EVAL does not run it again';

@*L = ();
Q[my $v; { BEGIN $v = 1 }; my $block = { BEGIN 42 }; @*L.push($block())].AST.EVAL;
is-deeply @*L, [42], 'a BEGIN that ran while parsing still gives its value where it stood';

