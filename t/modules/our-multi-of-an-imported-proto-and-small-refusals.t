use v6;
use Test;

# Things rakudo refuses, or takes, that mutsu did not (#24631). Checked against
# rakudo 2026.11.

plan 31;

# --- traits of the setting inside EVAL ------------------------------------
for <inlinable onlystar implementation-detail hidden-from-backtrace pure nodal> -> $trait {
    is EVAL("sub f() is $trait \{ 5 }; f"), 5, "is $trait on a sub in EVAL";
}
is EVAL('sub f() is revision-gated("6.d") { 5 }; f'), 5, 'is revision-gated on a sub in EVAL';
is EVAL('my proto f() is implementation-detail {*}; multi f() { 5 }; f'), 5, '... and on a proto';
throws-like 'sub f() is nonesuch { }', X::Comp::Trait::Unknown, 'an unknown trait is still refused';

# --- our multi ------------------------------------------------------------
is EVAL('use Test; our multi ok(Str $x, Str $y, Str $z) { $x ~ $y ~ $z }; ok("a", "b", "c")'), 'abc',
    'our multi adds to a proto the scope imports';
throws-like 'our multi zork($x) { }', X::Declaration::Scope::Multi, 'our multi without a proto';
throws-like 'use Test; our multi zork($x) { }', X::Declaration::Scope::Multi,
    '... also where a module is imported';
throws-like 'use Test; { our multi ok(Str $x, Str $y, Str $z) { } }', X::Declaration::Scope::Multi,
    '... and where only an outer scope imports the proto';

# --- names that look a symbol up ------------------------------------------
for <class role grammar module package> -> $kind {
    throws-like "$kind N$kind\::<a> \{ }", Exception, "$kind N::<a>",
        message => /"Unable to parse $kind definition"/;
}

# --- nominalize -----------------------------------------------------------
subset Even of Int where * %% 2;
subset Few of Even;
is Few.^nominalize.^name, 'Int', '.^nominalize of a subset';
is UInt.^nominalize.^name, 'Int', '... of UInt';
throws-like { Int.^nominalize }, X::Method::NotFound, 'a class has no .^nominalize';
throws-like { Positional.^nominalize }, X::Method::NotFound, '... nor has a role';
throws-like { Order.^nominalize }, X::Method::NotFound, '... nor an enum';

# --- Nil in a regex -------------------------------------------------------
is ("a" ~~ /$(Nil)/).raku, 'Nil', 'Nil matches nothing';
is ("ab" ~~ /a [ $(Nil) || b ]/).Str, 'ab', '... so an alternation goes on';
is ("ab" ~~ /a $(Nil)?/).Str, 'a', '... and a quantifier takes it zero times';
throws-like { "a" ~~ /<{ Nil }>/ }, X::Multi::NoMatch, 'an assertion of Nil dies',
    message => /'INTERPOLATE_ASSERTION(Match:D: Nil:U,'/;

# --- a multi as the step of a sequence ------------------------------------
{
    multi step($a) { $a + 1 }
    dies-ok { my @l = 1, &step ... 5 }, 'a multi without a proto gets every element';
    multi total(*@a) { @a.sum }
    is (1, 1, &total ... *)[^6].join(' '), '1 1 2 4 8 16', '... which a slurpy takes';
    proto pair-sum($, $) {*}
    multi pair-sum($a, $b) { $a + $b }
    is (1, 1, &pair-sum ... *)[^6].join(' '), '1 1 2 3 5 8', 'a proto says how many it gets';
    sub succ-of($a, :$by = 1) { $a + $by }
    is (1, &succ-of ... 4).join(' '), '1 2 3 4', 'a named parameter does not count';
}
