use v6;
use lib $*PROGRAM.parent(4).add('roast/packages/Test-Helpers/lib');
use Test;
use Test::Util;

# Two `multi sub` candidates with equivalent signatures make every call that
# reaches them ambiguous: the compiler says so about each of them (#24502).

my constant WORRY = 'with equivalent signatures';

sub worries(Str $code, Int $expected, Str $what) is test-assertion {
    is_run "$code; say 'ran'", { out => "ran\n", err => { .comb(WORRY) == $expected } }, $what;
}

is_run 'multi f(Int $x) { 1 }; multi f(Int $y) { 2 }; say "ran"', {
    out => "ran\n",
    err => {
        .starts-with(q:to/END/.chomp)
            Potential difficulties:
                Redeclaration of multi sub 'f' with equivalent signatures would lead to
                ambiguous dispatch:
            END
        and .contains('multi sub f (Int $y) {')
        and .contains('multi sub f (Int $x) {')
        and .contains('multi <HERE>f(Int $x)')
    },
}, 'both candidates are named, and the program runs';

my @warned =
    'multi f { 1 }; multi f() { 2 }'                            => 'no parameters',
    'multi f($x) { 1 }; multi f(Any \y) { 2 }'                  => 'an untyped parameter is Any',
    'multi f(@a) { 1 }; multi f(Positional $a) { 2 }'           => 'a sigil is a type',
    'multi f(Int @a) { 1 }; multi f(Positional[Int] $a) { 2 }'  => 'with its element type',
    'multi f($x = 1) { 1 }; multi f($x = 2) { 2 }'              => 'the defaults do not count',
    'multi f(*@a) { 1 }; multi f(**@b) { 2 }'                   => 'nor the kind of a slurpy',
    'multi f($x is copy) { 1 }; multi f($x) { 2 }'              => 'nor is copy',
    'multi f(:$a, :$b) { 1 }; multi f(:$b, :$a) { 2 }'          => 'nor the order of named ones',
    'multi f(:a(:$b)) { 1 }; multi f(:b(:$a)) { 2 }'            => 'nor the order of the names of one',
    'multi f([$a, $b]) { 1 }; multi f([$c, $d]) { 2 }'          => 'sub-signatures',
    'multi f(&c:(Int)) { 1 }; multi f(&d:(Int)) { 2 }'          => 'signatures of code',
    'class C { }; multi f(C:D $x) { 1 }; multi f(C:D $x) { 2 }' => 'a class of the program',
    'constant T = Int; multi f(T $x) { 1 }; multi f(Int $x) { 2 }' => 'another name of a type',
    'multi f($x --> Int) { 1 }; multi f($x) returns Int { 2 }'  => 'the same return type',
    'multi f { $^a }; multi f { $^b }'                          => 'placeholders',
    'proto f(|) {*}; multi f($x) { 1 }; multi f($x) { 2 }'      => 'with a proto',
    'sub g { multi f($x) { 1 }; multi f($x) { 2 } }; g; g'      => 'in a routine that runs twice',
    'EVAL q[multi f($x) { 1 }; multi f($x) { 2 }]'              => 'in an EVAL',
;
worries .key, 2, "warned: {.value}" for @warned;

my @silent =
    'multi f(Int $x) { 1 }; multi f(Str $x) { 2 }'              => 'other types',
    'multi f($x) { 1 }; multi f($x?) { 2 }'                     => 'an optional parameter',
    'multi f(Int:D $x) { 1 }; multi f(Int:U $x) { 2 }'          => 'other smileys',
    'multi f($x where 1) { 1 }; multi f($x where 1) { 2 }'      => 'a where clause',
    'multi f(1) { 1 }; multi f(1) { 2 }'                        => 'a literal',
    'multi f(UInt $x) { 1 }; multi f(UInt $x) { 2 }'            => 'a core subset',
    'subset P of Int; multi f(P $x) { 1 }; multi f(P $x) { 2 }' => 'a subset',
    'multi f(Int() $x) { 1 }; multi f(Int() $x) { 2 }'          => 'a coercion',
    'multi f($x) { 1 }; multi f($x) is default { 2 }'           => 'one is the default',
    'multi f($x is rw) { 1 }; multi f($x) { 2 }'                => 'one is rw',
    'multi f($x, :$b) { 1 }; multi f($x, :$c) { 2 }'            => 'other named parameters',
    'multi f(:$a!) { 1 }; multi f(:$a) { 2 }'                   => 'one requires its named parameter',
    'multi f(Int :a(:$b)) { 1 }; multi f(Str :a(:$b)) { 2 }'    => 'an alias with another type',
    'multi f($x --> Int) { 1 }; multi f($x --> Str) { "2" }'    => 'other return types',
    'multi f(Int $x;; $y) { 1 }; multi f(Int $x, $y) { 2 }'     => 'one parameter less decides',
    'multi f { $^a }; multi f { $^a + $^b }'                    => 'more placeholders',
    'class A { multi method f($x) { 1 }; multi method f($x) { 2 } }' => 'methods',
    'class C { }; multi f(C $x) { 1 }; { my class C { }; multi f(C $x) { 2 } }' => 'two classes of one name',
    'multi f($x) { 1 }; { proto f(|) {*}; multi f($x) { 2 } }'  => 'an inner proto starts a family',
    'no worries; multi f($x) { 1 }; multi f($x) { 2 }'          => 'no worries',
;
worries .key, 0, "silent: {.value}" for @silent;

worries 'multi f($x) { 1 }; { multi f($x) { 2 } }', 1, 'a nested candidate that ties with an outer one';

throws-like 'use fatal; multi f($x) { 1 }; multi f($x) { 2 }', X::Comp, 'an error under use fatal';

done-testing;
