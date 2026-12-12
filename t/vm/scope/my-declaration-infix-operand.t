use Test;

# A declaration without an initializer is a term: an infix after it, at
# statement level, applies to the declared variable
# (Operator::DynvarOr's `my $*dynvar //* 42`).

plan 6;

{
    my $x // 5;
    nok $x.defined, '`my $x // 5` declares $x and leaves it undefined';
}
{
    my $r = do { my $s ?? 1 !! 2 };
    is $r, 2, '`my $s ?? 1 !! 2` reads the fresh variable';
}
{
    my $r = do { my $w || 7 };
    is $r, 7, '`my $w || 7`';
}

sub infix:<//*>(\a, \b) is raw { a = b }
sub s { my $*dynvar //* 42; $*dynvar }
is s(), 42, 'a user infix assigns through the declared dynamic variable';

{
    my @a <== 1, 2, 3;
    is @a.elems, 3, 'a leftward feed into a declaration still works';
}
{
    my $y = 1;
    is $y, 1, 'an initialized declaration is unaffected';
}
