use Test;

# A nested routine's user trait runs at BEGIN time (#22310). Its argument
# may name a routine declared beside it, `is native(&lib)` as SSH::LibSSH
# writes it inside a sub body: the trait gets that routine, not Nil (#22453).

plan 4;

my @got;
multi sub trait_mod:<is>(Routine $r, :$probe!) {
    @got.push: $probe.^name ~ ':' ~ $probe();
}

sub outer() {
    sub lib() { 'libfoo' }
    sub g() is probe(&lib) { }
    g();
}

{
    sub helper() { 'h' }
    sub k() is probe(&helper) { }
}

is @got.elems, 2, 'both traits ran at compile time';
is @got[0], 'Sub:libfoo', 'the trait argument is the sibling routine';
is @got[1], 'Sub:h', 'a sibling routine in a bare block works too';
outer();
outer();
is @got.elems, 2, 'entering the enclosing sub does not run the trait again';
