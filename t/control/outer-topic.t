use Test;

# `$OUTER::_` is the topic of the scope around the block, also in a block that
# has a topic of its own.

plan 24;

my @got;
$_ = 'a'; for 1, 2 { @got.push: $OUTER::_ ~ $_ };
is @got.join(' '), 'a1 a2', 'in a for block';
@got = (); for 'a' { for 'b' { for 'c' { @got.push: $OUTER::_ ~ $OUTER::OUTER::_ ~ $_ } } };
is @got.join, 'bac', 'two scopes out';
given 'a' { given 'b' { is $OUTER::_, 'a', 'in a given' } };
given 'a' { for 'b' { is $OUTER::_, 'a', 'a for in a given' } };
for 'a' { given 'b' { is $OUTER::_, 'a', 'a given in a for' } };
$_ = 'a'; with 5 { is $OUTER::_, 'a', 'in a with' };
$_ = 'a'; if 5 -> $_ { is $OUTER::_, 'a', 'an if with a $_ parameter' };
$_ = 'a'; for 7 -> $_ { is $OUTER::_, 'a', 'a for with a $_ parameter' };
$_ = 'a'; given 5 { when 5 { is "$OUTER::_ $OUTER::OUTER::_", '5 a', 'a when is a scope with the topic of its given' } };

$_ = 'a';
is (1, 2).map({ $OUTER::_ ~ $_ }).join(' '), 'a1 a2', 'in a map block';
is (1, 2).grep({ $OUTER::_ eq 'a' }).join(' '), '1 2', 'in a grep block';
is (gather { take $OUTER::_ }).join, 'a', 'in a gather block';
is ($OUTER::_ ~ $_ for 1, 2).join(' '), 'a1 a2', 'a statement modifier for';
my &block = { $OUTER::_ ~ $_ };
is block(5), 'a5', 'in a block that is called';

$_ = 'a'; for 1, 2 { $OUTER::_ ~= $_ };
is $_, 'a12', 'an assignment goes to the outer topic';
$_ = 5; for 1, 2 { $OUTER::_++ };
is $_, 7, 'so does an increment';
$_ = 'a'; for 1 { is OUTER::<$_>, 'a', 'the subscript form' };

sub routine { $_ = 's'; my $seen; for 1 { $seen = $OUTER::_ }; $seen }
is routine, 's', 'in a sub';
class C { method m { $_ = 's'; my $seen; for 1 { $seen = $OUTER::_ }; $seen } }
is C.m, 's', 'in a method';

my @closures;
for 'x', 'y' { my $sub = sub { $OUTER::_ }; @closures.push: $sub };
is @closures.map({ .() }).join, 'xy', 'a closure keeps the topic it was made with';
@closures = ();
for 'x', 'y' { for 1 { @closures.push: { $OUTER::OUTER::_ } } };
is @closures.map({ .() }).join, 'xy', 'and one that is further out';

$_ = 'a'; { is $OUTER::_, 'a', 'a bare block has the topic of the scope around it' };
$_ = 'a'; for 1 { if 1 { is "$OUTER::_ $OUTER::OUTER::_", '1 a', 'an if block in a for' } };
is EVAL(q[$_ = 'e'; my $r; for 1 { $r = $OUTER::_ }; $r]), 'e', 'in an EVAL';
