use Test;

# The replacement of `s///` reads what code of the pattern assigned to a
# variable of the scope (#24508).

plan 19;

{
    $_ = 'ab';
    my $x = 'o';
    s/ {$x = 'z'} a /$x/;
    is $_, 'zb', 'a scalar';
    is $x, 'z', 'which keeps its value';
    s/ {$x = 'y'} z /<{$x}>/;
    is $_, '<y>b', 'a closure in the replacement';
}
{
    $_ = 'aab';
    my $n = 0;
    s:g/ a {$n++} /$n/;
    is $_, '22b', ':g runs the replacements after the matches';
    is $n, 2, 'and the count stays';
}
{
    my $s = 'ab';
    my $x = 'o';
    is ($s ~~ S/ {$x = 'z'} a /$x/), 'zb', 'S///';
    $s ~~ s/ {$x = 'y'} a /$x/;
    is $s, 'yb', 's/// on a variable';
}
{
    $_ = 'ab';
    my $x = 'o';
    s[ {$x = 'z'} a ] = $x;
    is $_, 'zb', 's[] = EXPR';
}
{
    $_ = 'ab';
    my @x = 1;
    s/ {@x = 3, 4} a /@x[]/;
    is $_, '3 4b', 'an array';
    my %h;
    s/ {%h<k> = 5} b /%h<k>/;
    is $_, '3 45', 'an element of a hash';
}
{
    $_ = 'ab';
    my $x = 1;
    my $n = 2;
    s/ {$x = 5; $n = 6} a /{$x + $n}/;
    is $_, '11b', 'two variables';
    $x = 9;
    s/ b /$x/;
    is $_, '119', 'an assignment outside of a pattern';
}
{
    my @r;
    for <ab ac> {
        my $c = 'o';
        my $s = $_;
        $s ~~ s/ {$c = "$_!"} a /$c/;
        @r.push: $s;
    }
    is-deeply @r, ['ab!b', 'ac!c'], 'a variable of the body of a loop';
}
{
    my $v = 'p';
    my &f = { $v };
    $_ = 'ab';
    s/ {$v = 'z'} a /{f()}/;
    is $_, 'zb', 'another closure over the variable';
}
sub in-a-routine {
    my $v = 'p';
    $_ = 'ab';
    s/ {$v = 'z'} a /$v/;
    $_ ~ $v
}
is in-a-routine(), 'zbz', 'in a routine';
is in-a-routine(), 'zbz', 'at its second call';
{
    $_ = 'ab';
    my $x = 'o';
    s/ a <?{ $x = 'z' }> /$x/;
    is $_, 'zb', 'an assertion';
    s/ (z) {$x = ~$0 x 3} /$x/;
    is $_, 'zzzb', 'a value made from a capture';
}
{
    $_ = 'ab';
    s/ :my $x = 'z'; a /{$x ~= 'q'; $x}/;
    is $_, 'zqb', 'a variable the pattern declares';
}
