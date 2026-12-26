use Test;

# #24488: a loop binds the Scalar of `$s`, whatever `$s` holds.

plan 23;

{ my $s = (1, 2); for $s -> \e { e = 3 }; is $s, 3, 'a List in $s, `\e`' }
{ my $s = 1..2; for $s -> \e { e = 3 }; is $s, 3, 'a Range in $s' }
{ my $s = (1, 2); for $s -> $e is rw { $e = 3 }; is $s, 3, '`is rw`' }
{ my $s = (1, 2); for $s { $_ = 3 }; is $s, 3, 'the topic' }
{ my $s = (1, 2); for $s <-> $e { $e = 3 }; is $s, 3, '`<->`' }
{ my $s = (1, 2); $_ = 3 for $s; is $s, 3, 'a modifier' }
{ my $s = (1, 2); for ($s) -> \e { e = 3 }; is $s, 3, 'in parentheses' }
{ my $s = (1, 2); for $s, 4 -> \e { e = 3; last }; is $s, 3, 'one of a list' }
{ my $s = (1, 2).Seq; for $s -> \e { is e.VAR.^name, 'Scalar', 'a Seq in $s' } }
{ my $s = (1, 2); my @n; for $s -> \e { @n.push: e.elems }; is @n, [2], 'one item' }

{ my $s = 5; my \x = $s; for x -> \e { e = 4 }; is $s, 4, 'a sigilless name of $s' }
{ my $s = 5; my \x = $s; for x { $_ = 4 }; is $s, 4, 'its topic' }
{ my $s = (1, 2); my \x = $s; for x -> \e { e = 4 }; is $s, 4, 'that holds a List' }
{ my @a = 1, 2; my \x = @a[0]; for x -> \e { e = 4 }; is @a, [4, 2], 'a sigilless element' }
{ my @a = 1, 2; my \x = @a; for x -> \e { e = 4 }; is @a, [4, 4], 'a sigilless Array' }
{
    sub f(\v) { for v { $_ = 4 } }
    my $z = 3;
    f($z);
    is $z, 4, 'a sigilless parameter';
    $z = (3, 4);
    f($z);
    is $z, 4, 'a sigilless parameter that holds a List';
}

throws-like { my \x = 5; for x -> \e { e = 4 } }, X::Assignment::RO, 'a bare value';
throws-like { my \x = (1, 2); for x -> \e { e = 4 } }, X::Assignment::RO, 'a bare List';
throws-like { sub f { 5 }; for f() -> \e { e = 4 } }, X::Assignment::RO, 'an answered value';
dies-ok { for $[1, 2] -> \e { e = 5 } }, 'the Scalar of `$[...]` is read-only';
dies-ok { my \x = $[1, 2]; x = 3 }, 'in a sigilless name too';

{ my $o = 5; for $o -> \e { is e.VAR.name, '$o', 'the container is named after the variable' } }
