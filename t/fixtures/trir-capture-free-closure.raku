# Fixture for t/routines/closure/adr20992-trir-capture-free-closure.t: routines
# whose only inner code is a capture-free WhateverCode literal, written the way
# JSON::Fast's `pretty-associative` is.
use nqp;
my $sorted = False;
my str @out;

sub assoc(\associative --> Nil) {
    my \pairs := $sorted
      ?? associative.sort($sorted<> =:= True ?? *.key !! $sorted)
      !! associative.list;
    for pairs {
        nqp::push_s(@out, .key.Str);
        nqp::push_s(@out, '=');
        nqp::push_s(@out, .value.Str);
        nqp::push_s(@out, ',');
    }
}

sub make-keyer() {
    *.key
}

sub is-true($x) {
    $x<> =:= True
}

sub run() {
    @out = ();
    $sorted = False;
    assoc({ a => 1 });
    $sorted = True;
    assoc({ c => 3, a => 1, b => 2 });
    $sorted = *.value;
    assoc({ x => 9, y => 7 });
    say "assoc => @out.join('')";
    my $k1 = make-keyer();
    my $k2 = make-keyer();
    my $p = (q => 5);
    say "keyer => {$k1($p)} {$k1.WHAT.^name} {$k1 === $k2}";
    say "same => {is-true(True)} {is-true(False)} {is-true(1)}";
}

run() for ^2;
