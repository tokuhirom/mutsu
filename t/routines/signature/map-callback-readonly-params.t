use Test;

# The `$` parameter of a pointy block passed to .map, .grep and .first is
# read-only, and a type object it (or the topic) holds is a value under [...].

plan 21;

throws-like { (1, 2).map(-> $x { $x = 3 }).eager }, X::AdHoc, 'assigning the parameter of a .map block';
dies-ok { (1, 2).map(-> $x { $x++; $x }).eager }, 'stepping it';
dies-ok { (1, 2).map(-> $x { for 1 { $x = 3 } }).eager }, 'assigning it in a nested block';
dies-ok { (1, 2, 3, 4).map(-> $x, $y { $y = 3 }).eager }, 'the second of two parameters';
dies-ok { (1, 2).grep(-> $x { $x = 3 }).eager }, '.grep';
dies-ok { (1, 2).first(-> $x { $x = 3 }) }, '.first';
{
    my @a = 1, 2;
    sub r($q is rw) { $q = 9 }
    dies-ok { @a.map(-> $x { r($x) }).eager }, 'an is rw parameter refuses it';
    is-deeply @a, [1, 2], 'the array is unchanged';
    is-deeply @a.map(-> $x is copy { $x = 3 }).List, (3, 3), 'an is copy parameter can be assigned';
    is-deeply @a, [1, 2], '... without writing the array';
    @a.map(-> $x is rw { $x = 3 }).eager;
    is-deeply @a, [3, 3], 'an is rw parameter writes the array';
}
{
    my $x = 5;
    try (1, 2).map(-> $x { $x = 1 }).eager;
    $x = 6;
    is $x, 6, 'a variable of the same name stays writable';
}

is-deeply (Int, Str).map({ .[0] }).List, (Int, Str), 'the topic of .map';
is-deeply (Int, Str).map({ $^x[0] }).List, (Int, Str), 'a placeholder parameter';
is-deeply (Int, Str).map(-> $x { $x[0] }).List, (Int, Str), 'a pointy parameter';
is-deeply (Int, Str).grep(-> $x { $x[0] === Str }).List, (Str,), 'the parameter of .grep';
is-deeply (gather { given Int { take .[0] } }).List, (Int,), 'the topic of given';
is-deeply (gather { for Int, Str { take $_[0] } }).List, (Int, Str), 'the topic of for';
{
    my $t = Int;
    is-deeply (gather { given $t { take .[0] } }).List, (Any,), 'a topic that is a variable has no element yet';
}
is-deeply (a => Int).value[0], Int, 'the value of a Pair';
is-deeply (do { Int })[0], Int, 'the value of a block';
