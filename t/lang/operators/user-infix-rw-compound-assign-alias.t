use Test;

# A user-declared infix that aliases a compound assignment through an
# `is rw` left operand (`my &infix:<minus_gleich> = sub ($a is rw, $b)
# { $a -= $b }`), as the German, Chinese and Spanish localization
# distributions declare them (#19868). The first call promotes the
# caller's slot to a shared cell (ADR-19693 stage 3a); a later call on
# the same variable, after a plain re-assignment, must still write
# that variable. Every expected value was checked against rakudo.

plan 9;

my &infix:<plus_eq>  = sub ($a is rw, $b) { $a += $b };
my &infix:<minus_eq> = sub ($a is rw, $b) { $a -= $b };
my &infix:<times_eq> = sub ($a is rw, $b) { $a *= $b };
my &infix:<div_eq>   = sub ($a is rw, $b) { $a /= $b };

{
    my $x = 10;
    $x plus_eq 5;
    is $x, 15, 'first alias call writes the variable';
    $x = 20;
    $x minus_eq 5;
    is $x, 15, 'a second alias call after a re-assignment writes it too';
    $x = 3;
    $x times_eq 4;
    is $x, 12, 'a third alias call after a re-assignment';
    $x = 20;
    $x div_eq 4;
    is $x, 5, 'a fourth alias call after a re-assignment';
}

{
    my $y = 10;
    $y minus_eq 5;
    $y = 20;
    $y minus_eq 5;
    is $y, 15, 'the same alias twice around a re-assignment';
}

{
    my $z = 10;
    infix:<plus_eq>($z, 5);
    $z = 20;
    infix:<minus_eq>($z, 5);
    is $z, 15, 'the named call form after a re-assignment';
}

sub routine() {
    my $v = 1;
    $v plus_eq 1;
    $v = 10;
    $v plus_eq 1;
    $v
}
is routine(), 11, 'inside a routine body';

{
    my $w = 10;
    $w plus_eq 5;
    $w = 20;
    is ($w minus_eq 5), 15, 'the alias returns the updated value';
}

# The distributions build the alias inside `sub EXPORT` and hand it out
# through a hash; a closure that came from another routine's frame.
sub exports() {
    my %e;
    my &infix:<sub_eq> = sub ($a is rw, $b) { $a -= $b };
    %e<&infix:<sub_eq>> = &infix:<sub_eq>;
    %e
}
my &infix:<sub_eq> = exports()<&infix:<sub_eq>>;
{
    my $u = 10;
    $u sub_eq 5;
    $u = 20;
    $u sub_eq 5;
    is $u, 15, 'an alias closure handed out by another routine';
}
