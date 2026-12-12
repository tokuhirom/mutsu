use v6;
use Test;

# `$v.var.VAR does R` in a variable trait handler mixes R into the variable's
# container even where `.var` answers the variable's cell (ADR-20492 §5.3):
# a declaration inside an expression (#21391), and one whose trait the
# parser runs.

plan 3;

role Doc[Str:D $doc] { has $.doc is rw = $doc; }
multi trait_mod:<is>(Variable:D $v, Str:D :$doc!) { $v.var.VAR does Doc[$doc] }

my $dog is doc('barks');
is $dog.VAR.doc, 'barks', 'a statement-level declaration';

{
    my $cat is doc('meow');
    is $cat.VAR.doc, 'meow', 'a block-nested declaration';
}

sub id(\x) { x }
id(my $cow is doc('moo'));
is $cow.VAR.doc, 'moo', 'a declaration inside an expression';
