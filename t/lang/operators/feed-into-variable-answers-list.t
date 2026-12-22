use Test;

# A feed into a variable appends its source's `.list` and answers that list.

plan 11;

{
    my @x;
    my \s = do { (1, 2).map(* + 1) ==> @x };
    is-deeply s, (2, 3), 'a fed Seq answers a List';
    is-deeply @x, [2, 3], '... and fills the sink';
}
{
    my (@x, @y);
    (1, 2).map(* + 1) ==> @x ==> @y;
    is-deeply @y, [2, 3], 'a second sink reads the same elements';
}
{
    my @x;
    my \s = do { (1..3) ==> @x };
    is-deeply s, (1, 2, 3), 'a Range answers a List';
}
{
    my @x;
    my \s = do { 5 ==> @x };
    is-deeply s, (5,), 'a scalar answers a one-element List';
}
{
    my (@x, @y) := [], [1, 2];
    my \s = do { @y ==> @x };
    s.push(3);
    is-deeply @y, [1, 2, 3], 'an Array answers itself';
    is-deeply @x, [1, 2], '... and the sink has its own elements';
}
{
    my @x;
    my $q = (1, 2);
    my \s = do { $q ==> @x };
    is s.raku, '(1, 2)', 'a scalar-held List loses its itemization';
}
{
    my %x;
    my \s = do { (a => 1, b => 2).map({ $_ }) ==> %x };
    is s.elems, 2, 'a hash sink leaves the source readable';
    is-deeply %x, { a => 1, b => 2 }, '... and is filled';
}
{
    my class F { method list { (8,) } }
    my @x;
    F.new ==> @x;
    is-deeply @x, [8], 'the source is asked for its .list';
}
