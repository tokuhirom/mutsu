use Test;

# #24488: `my \y := $_` binds the container the topic is.

plan 14;

{ my $a = 1; given $a { my \y := $_; y = 6 }; is $a, 6, '`given`' }
{ my $a = 1; given $a { my \y = $_; y = 6 }; is $a, 6, '`given`, `=`' }
{ my $a = 1; with $a { my \y := $_; y = 6 }; is $a, 6, '`with`' }
{ my $a = 1; for $a { my \y := $_; y = 6 }; is $a, 6, '`for $a`' }
{ my @a = 1, 2; for @a { my \y := $_; y = 6 }; is @a, [6, 6], '`for @a`' }
{ my @a = 1, 2; for @a { my \y = $_; y++ }; is @a, [2, 3], '`y++`' }
{ my @a = 1, 2; given @a[0] { my \y := $_; y = 6 }; is @a, [6, 2], 'an element' }
{ my @a = 1, 2; given @a { my \y := $_; y = 6, 7 }; is @a, [6, 7], 'an Array' }
{ my %h = a => 1; for %h.values { my \y := $_; y = 6 }; is %h<a>, 6, '`.values`' }
{ my $a = 1; given $a { my \y := $_; my \z := y; z = 6 }; is $a, 6, 'a name of the name' }
{ my $a = 1; given $a { for 1..1 -> $q { my \y := $_; y = 6 } }; is $a, 6, 'an inner block' }
{ given 5 { my \y := $_; is y.VAR.^name, 'Int', 'a value is no container' } }
throws-like { given 5 { my \y := $_; y = 6 } }, X::Assignment::RO, 'and refuses a store';
throws-like { for 1, 2 { my \y := $_; y = 6 } }, X::Assignment::RO, 'in a loop too';
