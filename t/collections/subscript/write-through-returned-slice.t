use Test;

# A routine whose value is a slice answers the containers of the elements, of
# the missing ones too, and a List a method answers is written through.

plan 27;

{
    my %h = a => 1;
    sub f { %h<a c> }
    f()[1] = 5;
    is-deeply %h, {a => 1, c => 5}, 'a missing key of a hash';
    f()[0]++;
    is-deeply %h, {a => 2, c => 5}, 'a key it has';
}
{
    my %h;
    sub f { %h<a c> }
    is f().raku, '(Any, Any)', 'the missing values read as Any';
    is %h.elems, 0, '... and reading creates nothing';
    nok f().any.defined, 'a Junction of them';
    is (any(f()) ~~ Any:U), True, '... and its type';
    $_ = 7 for f();
    is-deeply %h, {a => 7, c => 7}, 'a loop';
}
{
    my %h;
    sub f(*@k) { %h{@k} }
    f('m', 'n')[1] = 8;
    is-deeply %h, {n => 8}, 'computed keys';
}
{
    my @a = 1;
    sub f { @a[0, 3] }
    f().map({ $_ = 5 }).eager;
    is-deeply @a.map({ $_ // 0 }).List, (5, 0, 0, 5), '.map past the end of an array';
}
{
    my @a = 1;
    sub f { return @a[0, 2] }
    f()[1].push(3);
    is-deeply @a[2], [3], '.push on a missing element';
}
{
    my $h = {a => 1};
    sub f { $h<a c> }
    f()[1] = 3;
    is-deeply $h, {a => 1, c => 3}, 'a hash in a scalar';
}
{
    my %h = a => {b => 1};
    sub f { %h<a><b c> }
    f()[1] = 4;
    is-deeply %h, {a => {b => 1, c => 4}}, 'a nested hash';
}
{
    my @a = [[1, 2], [3, 4]],;
    sub f { @a[0][1][0, 1] }
    f()[1] = 5;
    is-deeply @a[0][1], [3, 5], 'a nested array';
}
{
    my Int %h;
    sub f { %h<a c> }
    dies-ok { f()[0] = 'x' }, 'the type of the hash is checked';
    f()[1] = 4;
    is %h<c>, 4, '... and a value of that type stored';
}
{
    my $l = (1, 2, 3);
    sub f { $l[0, 2] }
    dies-ok { f()[0] = 3 }, 'the elements of a List are values';
}

class Holder {
    has %.h = z => 1;
    has @.a = 1, 2;
    has $.s = {a => 1};
    has $.x = 1;
    method keys-of { %!h<z c> }
    method items { @!a[0, 1] }
    method span { @!a[0..1] }
    method scalar { $!s<a c> }
    method accessor { %.h<z c> }
    method pair { ($!x, 2) }
}
{
    my $o = Holder.new;
    $o.keys-of[0] = 5;
    is-deeply $o.h, {z => 5}, 'a method: a key of an attribute';
    $o.keys-of[1] = 6;
    is-deeply $o.h, {z => 5, c => 6}, '... a missing one';
    $o.accessor[1]++;
    is $o.h<c>, 7, '... through the accessor';
    $o.items[0] = 5;
    is-deeply $o.a, [5, 2], 'an element of an attribute';
    $o.span[0, 1] = 8, 9;
    is-deeply $o.a, [8, 9], '... a slice of the answer';
    ($o.items)[1] = 3;
    is-deeply $o.a, [8, 3], '... in parentheses';
    $o.scalar[1] = 5;
    is-deeply $o.s, {a => 1, c => 5}, 'a hash in a scalar attribute';
    $o.pair[0] = 5;
    is $o.x, 5, 'a list with an attribute in it';
    dies-ok { $o.pair[1] = 5 }, '... and a value';
}
{
    my $x = 1;
    my $o = class { has $.l }.new(l => ($x, 2));
    $o.l[0] = 5;
    is $x, 5, 'a List attribute that holds a variable';
}
{
    my %h;
    my $x := %h<q>;
    nok any($x).defined, 'a Junction of a bound missing element';
}
