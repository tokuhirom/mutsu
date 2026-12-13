use Test;

# A class that does a parametric role with a block argument whose array or
# hash placeholder (`@^a`, `%^h`) is the block's own parameter composes at
# parse time, as one with a scalar placeholder (`$^a`) does, so a later BEGIN
# is not held in the prologue (#20911 slice 1). Every expectation is what
# rakudo prints.

plan 4;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'role Q[&c] { method r { c([1, 2, 3]) } }; class C does Q[{ @^a.elems }] { }; BEGIN say "early"; 1 +;',
        'an array placeholder',
    'role Q[&c] { method r { c({ k => 7 }) } }; class C does Q[{ %^h<k> }] { }; BEGIN say "early"; 1 +;',
        'a hash placeholder',
) -> $code, $what {
    is run-code($code), "early\n", "$what: the BEGIN after the class runs at parse time";
}

role Q[&c] { method r($v) { c($v) } }
class A does Q[{ @^a.elems }] { }
class H does Q[{ %^h.keys.sort.join(',') }] { }
is A.r([1, 2, 3]), 3, 'the array placeholder block is called with its argument';
is H.r({ b => 1, a => 2 }), 'a,b', 'the hash placeholder block too';
