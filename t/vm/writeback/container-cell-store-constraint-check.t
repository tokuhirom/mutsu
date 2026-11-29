use Test;

# A store through a shared scalar container checks the container's own
# constraint. An untyped container accepts anything; a typed one, a
# `where`-constrained attribute container and a native one still check,
# coerce or reject on every store, whichever alias the store goes through.

plan 8;

{
    my $s = 0;
    my &bump = { $s = $s + 1 };
    bump() for ^3;
    is $s, 3, 'an untyped captured scalar takes every store';
    my $r := $s;
    $r = 'text';
    is $s, 'text', 'an untyped container accepts a value of another type';
    $r = Nil;
    ok $s === Any, 'Nil resets an untyped container to Any';
}

{
    my Int $x = 1;
    my $r := $x;
    $r = 5;
    is $x, 5, 'a typed container takes a matching store through an alias';
    throws-like { $r = 'no' }, X::TypeCheck::Assignment,
        'a typed container rejects a mismatched store through an alias';
    is $x, 5, 'the rejected store left the value alone';
}

{
    my uint8 @u = 0;
    my $q := @u[0];
    $q = 257;
    is @u[0], 1, 'a native element container narrows the stored value';
}

{
    my Mu $m;
    my $r := $m;
    $r = Mu;
    ok $m === Mu, 'a Mu container accepts Mu';
}
