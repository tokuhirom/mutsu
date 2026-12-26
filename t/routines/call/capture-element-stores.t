use Test;

# A store through a Capture reaches the containers it holds.

plan 13;

{
    my ($x, $y) = 1, 2;
    my $c = \($x, $y);
    $c[0, 1] = 5, 6;
    is ($x, $y), (5, 6), '$c[0, 1] = ... writes both variables';
    $c[*] = 7, 8;
    is ($x, $y), (7, 8), '$c[*] = ... writes both variables';
    $c[0]++;
    is $x, 8, '$c[0]++ writes the variable';
}
{
    my ($x, $y) = 1, 2;
    my $c = \(a => $x, b => $y);
    $c<a b> = 5, 6;
    is ($x, $y), (5, 6), '$c<a b> = ... writes both variables';
}
{
    my ($x, $y) = 1, 2;
    sub f(|c) { c[0, 1] = 3, 4 }
    f($x, $y);
    is ($x, $y), (3, 4), 'a slice store through |c writes the arguments';
}
{
    sub f($x) { my $c = \($x); $c[0] = 3; $x }
    dies-ok { f(1) }, 'a read-only parameter in a Capture refuses a store';
    sub g($x) { \($x)[0] = 3; $x }
    dies-ok { g(1) }, '... and in a Capture that is subscripted at once';
    sub h($x is copy) { \($x)[0] = 3; $x }
    is h(1), 3, 'an "is copy" parameter takes it';
    sub r($x) { \($x).raku }
    is r(1), '\(1)', 'the Capture shows the value of a read-only parameter';
}
{
    my $b = <a a>.BagHash;
    my $c = \($b<a>, $b<b>);
    is $c.raku, '\(2, 0)', 'a Capture of BagHash elements shows the weights';
    $c[0]++;
    $c[1] = 4;
    is $b<a>, 3, '$c[0]++ writes the BagHash';
    is $b<b>, 4, '$c[1] = 4 adds the key';
}
{
    my $m = (a => 2.5).MixHash;
    sub f(|c) { c[0] = 1.5 }
    f($m<a>);
    is $m<a>, 1.5, 'an element of a MixHash given to |c is written';
}
