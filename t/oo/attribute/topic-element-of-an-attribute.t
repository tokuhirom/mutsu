use v6;
use Test;

# The topic of a `given`/`with` used as a value is the container of the element
# it names, also when the element is not one of a variable.

plan 19;

class C {
    has @.l is rw = 1, 2;
    has %.h = a => 1;
    has $.s = [1, 2];
    method array   { my $r = do given @!l[0] { $_ = 3 }; $r }
    method hash    { my $r = do given %!h<a> { $_ = 3 }; $r }
    method dot     { my $r = do given @.l[0] { $_ = 4 }; $r }
    method itself  { my $r = do given self.l[0] { $_++ }; $r }
    method scalar  { my $r = do given $!s[1] { $_++ }; $r }
    method with    { my $r = ($_++ with @!l[1]); $r }
    method subst   { my $r = do given @!l[0] { s/b/x/ }; $r }
}

{
    my $c = C.new;
    is $c.array, 3, 'do given @!l[0] answers the value of its block';
    is-deeply $c.l, [3, 2], '... and writes the element';
    $c.hash;
    is $c.h<a>, 3, 'do given %!h<a> writes the entry';
    $c.dot;
    is-deeply $c.l, [4, 2], 'do given @.l[0]';
    $c.itself;
    is-deeply $c.l, [5, 2], 'do given self.l[0]';
    $c.scalar;
    is-deeply $c.s, [1, 3], 'do given $!s[1]';
    is $c.with, 2, 'the value of $_++ with @!l[1]';
    is-deeply $c.l, [5, 3], '... which writes the element';
}
{
    my $c = C.new(l => <abc d>);
    $c.subst;
    is $c.l[0], 'axc', 'a substitution writes it';
}
{
    my $c = C.new;
    my $r = do given $c.l[0] { $_ = 7 };
    is-deeply $c.l, [7, 2], 'an element of an accessor';
    $r = do given $c.h<a> { $_ = 7 };
    is $c.h<a>, 7, '... and an entry';
    $r = do given $c.h<z> { .defined };
    nok $c.h<z>:exists, 'reading a missing entry makes none';
}
{
    my @z = 1, 2;
    sub f { @z }
    is (do given f()[0] { $_ = 3; $_ }), 3, 'an element of a routine\'s answer';
    is-deeply @z, [3, 2], '... is written';
    is (do given (my @y = 1, 2)[0] { $_ = 5; $_ }), 5, 'an element of a declaration';
    my $r = do given @z.list[1] { $_ = 6 };
    is-deeply @z, [3, 6], 'an element of .list';
    my @m = [1, 2], [3, 4];
    $r = do given @m[1;0] { $_ = 9 };
    is-deeply @m, [[1, 2], [9, 4]], 'an element of two subscripts';
}
{
    my $s = 1;
    my $r = do given $s.item { ($_, my $q) = 3, 4 };
    is $s, 3, 'a list assignment writes the topic';
    dies-ok { my $x = do given (1, 2)[0] { $_ = 5 } }, 'a value is still refused';
}
