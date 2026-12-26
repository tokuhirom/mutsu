use v6;
use Test;
use MONKEY-SEE-NO-EVAL;

# A program's own routine named like a core one is what a call of the name
# reaches, also where the compiler rewrites a call of the core routine (#24347).

plan 43;

my @pair = 1, 2;

{
    sub slip($x, $y) { "$x$y" }
    is-deeply (slip(|@pair), 3), ('12', 3), 'slip(|@a) in a list';
    is-deeply [slip(|@pair), 3], ['12', 3], 'slip(|@a) in an array';
    my @into = slip(|@pair), 3;
    is-deeply @into, ['12', 3], 'slip(|@a) assigned to an array';
    my ($p, $q) = slip(|@pair), 3;
    is "$p $q", '12 3', 'slip(|@a) in a list assignment';
    is-deeply (1,).map({ (slip(|@pair), 3) }).List, (('12', 3),), 'in a map block';
    is-deeply EVAL('(slip(|@pair), 3)'), ('12', 3), 'in an EVAL';
}
{
    is-deeply (slip(|@pair), 3), ('12', 3), 'a routine declared after the call';
    is-deeply (1,).map({ (slip(|@pair), 3) }).List, (('12', 3),), '... in a map block';
    sub slip($x, $y) { "$x$y" }
}
{
    my &slip = -> $x, $y { "$x$y" };
    is-deeply (slip(|@pair), 3), ('12', 3), 'a code variable';
    sub with-param(&slip) { (slip(|@pair), 3) }
    is-deeply with-param(-> $x, $y { "p$x$y" }), ('p12', 3), 'a code parameter';
}
is-deeply (slip(|@pair), 3), (1, 2, 3), 'the core slip outside those blocks';
{
    my @a = 1, 2;
    sub slip(@x) { @x.WHAT }
    is-deeply (slip(@a), 3), (Array, 3), 'slip(@a) gets the array itself';
}

# Each gets the array, and answers what a list of its elements would not.
{
    sub sort(@x)     { @x.push(5); 'own' }
    my @a = 1, 2; my @b = sort(@a), 3;
    is-deeply @a, [1, 2, 5], 'sort gets the array'; is-deeply @b, ['own', 3], '... and answers';
    is-deeply (sort(@a).map({ $_ }).List, 1), (('own',), 1), 'as the source of a map';
    my $kept = sort(@a);
    is $kept, 'own', 'stored in a scalar';
}
{
    sub reverse(@x)  { @x.push(5); 'own' }
    my @a = 1, 2; my @b = reverse(@a), 3;
    is-deeply @a, [1, 2, 5], 'reverse gets the array'; is-deeply @b, ['own', 3], '... and answers';
}
{
    sub unique(@x)   { @x.push(5); 'own' }
    my @a = 1, 2; my @b = unique(@a), 3;
    is-deeply @a, [1, 2, 5], 'unique gets the array'; is-deeply @b, ['own', 3], '... and answers';
}
{
    sub squish(@x)   { @x.push(5); 'own' }
    my @a = 1, 2; my @b = squish(@a), 3;
    is-deeply @a, [1, 2, 5], 'squish gets the array'; is-deeply @b, ['own', 3], '... and answers';
}
{
    sub map(&b, @x)  { @x.push(5); 'own' }
    my @a = 1, 2; my @b = map({ $_ }, @a), 3;
    is-deeply @a, [1, 2, 5], 'map gets the array'; is-deeply @b, ['own', 3], '... and answers';
}
{
    sub values(@x)   { @x.push(5); 'own' }
    my @a = 1, 2; my @b = values(@a), 3;
    is-deeply @a, [1, 2, 5], 'values gets the array'; is-deeply @b, ['own', 3], '... and answers';
}
{
    sub list(@x)     { @x.push(5); 'own' }
    my @a = 1, 2; my @b = list(@a), 3;
    is-deeply @a, [1, 2, 5], 'list gets the array'; is-deeply @b, ['own', 3], '... and answers';
}
{
    sub pairs(@x)    { @x.push(5); 'own' }
    my @a = 1, 2; my @b = pairs(@a), 3;
    is-deeply @a, [1, 2, 5], 'pairs gets the array'; is-deeply @b, ['own', 3], '... and answers';
}
{
    sub values(%h) { 'own' }
    my %h = a => 1; my @seen;
    for values(%h) { @seen.push: $_ }
    is-deeply @seen, ['own'], 'for values(%h)';
}

# Around a method.
class InBody {
    sub slip($x, $y) { "$x$y" }
    sub WHAT($x) { 'own' }
    method list-of() { (slip(|@pair), 3) }
    method what() { WHAT(5) }
    method what-in-eval() { EVAL 'WHAT(5)' }
}
is-deeply InBody.list-of, ('12', 3), 'slip of a class body in a method';
is InBody.what, 'own', 'WHAT of a class body in a method';
is InBody.what-in-eval, 'own', '... in an EVAL there';
{
    class Later {
        has $.default = HOW(5);
        method what() { HOW(5) }
        method mapped() { (1, 2).map({ HOW(5) }).List }
        method gathered() { (gather { take HOW(5) }).List }
    }
    sub HOW($x) { 'own' }
    is Later.what, 'own', 'a routine declared after the class';
    is Later.new.default, 'own', '... in an attribute default';
    is-deeply Later.mapped, ('own', 'own'), '... in a map block of a method';
    is-deeply Later.gathered, ('own',), '... in a gather of a method';
}
role InRole { sub WHAT($x) { 'own' }; method what() { WHAT(5) } }
class DoesRole does InRole { }
is DoesRole.what, 'own', 'WHAT of a role body';
{
    sub WHAT($x) { 'own' }
    is EVAL('WHAT(5)'), 'own', 'WHAT in an EVAL';
}
is-deeply WHAT(5), Int, 'the core WHAT outside';

# The core routines still hand out containers.
{
    my @a = 1, 2;
    for slip(@a) { $_++ }
    is-deeply @a, [2, 3], 'for slip(@a) writes the elements';
    my %h = a => 1;
    for values(%h) { $_++ }
    is-deeply %h, %(a => 2), 'for values(%h) writes the values';
}
