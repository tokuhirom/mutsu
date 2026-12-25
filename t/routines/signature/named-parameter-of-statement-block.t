use v6;
use Test;

# The named parameters of the block of a statement: no statement passes one,
# and `for` hands out its elements to the positional ones only.

plan 40;

my $missing = /"Required named parameter 'a' not passed"/;
sub missing(&code, Str $what) {
    throws-like &code, Exception, $what, message => $missing;
}
my $many = /"Too many positionals passed; expected 0 arguments but got 1"/;
sub many(&code, Str $what) {
    throws-like &code, Exception, $what, message => $many;
}

# A required one, written or as a placeholder.
missing { if 5 -> :$a! { } }, 'if';
missing { if 0 { } else -> :$a! { } }, 'else';
missing { unless 0 -> :$a! { } }, 'unless';
missing { unless 0 { $:a } }, 'unless, placeholder';
missing { with 5 -> :$a! { } }, 'with';
missing { with 5 { $:a } }, 'with, placeholder';
missing { without Int { $:a } }, 'without, placeholder';
missing { with Int { } else { $:a } }, 'with ... else, placeholder';
missing { while 1 -> :$a! { last } }, 'while';
missing { while 1 { $:a; last } }, 'while, placeholder';
missing { until 0 { $:a; last } }, 'until, placeholder';
missing { repeat { $:a } while 0 }, 'repeat, placeholder';
missing { repeat { $^x; $:a } while 0 }, 'repeat, beside a positional';
missing { for 1 -> $x, :$a! { } }, 'for';
missing { for 1 { $^x; $:a } }, 'for, placeholders';
missing { { $^x; $:a } for 1 }, 'for modifier, placeholders';
missing { { $:a } with 1 }, 'with modifier, placeholder';
missing { when Any { $:a } }, 'when';
missing { { $:a }; 1 }, 'a bare block';

# `for` and `given` always pass a value.
many { for 1 -> :$a { } }, 'for with a named parameter only';
many { for 1 { $:a } }, 'for with a named placeholder only';
many { { $:a } for 1 }, 'for modifier with a named placeholder only';
many { given 1 -> :$a { } }, 'given with a named parameter only';
is (for () { $:a }).elems, 0, 'a loop without elements calls nothing';

# An optional one has its default.
is do { with 5 -> :$a = 4 { $a } }, 4, 'with';
is do { without Int -> :$a = 4 { $a } }, 4, 'without';
is do { if 0 { } else -> :$a = 4 { $a } }, 4, 'else';
is do { unless 0 -> :$a = 4 { $a } }, 4, 'unless';
my @seen;
while 1 -> :$a = 4 { @seen.push($a); last }
repeat -> :$a = 5 { @seen.push($a) } while 0;
is @seen, [4, 5], 'while and repeat';
is do { with 5 -> *%h { %h.elems } }, 0, 'a slurpy hash in with';

# `for` takes as many elements as it has positional parameters.
is (for 1, 2 -> $x, :$a = 5 { $x + $a }), (6, 7), 'one positional';
is (for 1, 2 -> $x, :$a = $x * 2 { $a }), (2, 4), 'a default that uses it';
is (for 1..4 -> $x, $y, :$a = 7 { "$x$y$a" }), <127 347>, 'two positionals';
is (for (1, 2), (3, 4) -> ($x, $y), :$a = 5 { "$x$y$a" }), <125 345>, 'a sub-signature';
is (for 1, 2 -> *@x, :$a = 5 { "@x[]$a" }), <15 25>, 'a slurpy';
is (-> $x, :$a = 5 { "$x$a" } for 1, 2), <15 25>, 'before a modifier';
my @w = 1, 2;
for @w -> $x is rw, :$a = 7 { $x = $a }
is @w, [7, 7], 'the positional is still the element';
my @c;
for 1..6 -> $x, $y, :$a = 7 { next if $x == 1; @c.push($x); last if $x == 3 }
is @c, [3], 'next and last';
sub f { for 1, 2 -> $x, :$a = 7 { return $a } }
is f, 7, 'return';
is (for 1, 2 -> $x, :$a = 5, *%h { $a + %h }), (5, 5), 'beside a slurpy hash';
