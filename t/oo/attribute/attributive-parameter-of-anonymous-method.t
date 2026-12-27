use v6;
use Test;

# `method ($!v)` in a class body assigns to the attribute of the invocant.

plan 3;

class Plain {
    has $.v;
    my $s = method ($!v) { $!v };
    method run { $s(self, 42) }
}
my $p = Plain.new;
is $p.run, 42, 'the method answers what it stored';
is $p.v, 42, 'and the attribute holds it';

class Early {
    has $.v;
    BEGIN my $s = method ($!v) { $!v };
    method run { $s(self, 43) }
}
is Early.new.run, 43, 'a method made in a BEGIN';
