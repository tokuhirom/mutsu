use v6;
use Test;

# The topic of `given` and `with` is the container that `.item`, a `do` block
# or a `try` block answers.

plan 19;

{ my $y = 5; given $y.item { $_ = 3 }; is $y, 3, 'given $y.item' }
{ my $y = 5; given item($y) { $_++ }; is $y, 6, 'given item($y)' }
{ my $y = 5; given do { $y } { $_ = 3 }; is $y, 3, 'given do { $y }' }
{ my $y = 5; given (try $y) { $_ = 3 }; is $y, 3, 'given (try $y)' }
{ my $y = 5; given do { if 1 { $y } } -> $x is rw { $x = 3 }; is $y, 3, 'an is rw parameter' }
{ my @a = 1, 2; given @a[0].item <-> $x { $x = 3 }; is-deeply @a, [3, 2], '@a[0].item <-> $x' }
{ my %h; given do { %h<a><b> } { $_ = 3 }; is-deeply %h, {a => {b => 3}}, 'a missing element' }
{ my $y = 'abc'; given do { $y } { s/b/X/ }; is $y, 'aXc', 's/// in the block' }
{ my $y = 5; $_ = 3 given $y.item; is $y, 3, 'the modifier' }

{ my $y = 5; with $y.item { $_ = 3 }; is $y, 3, 'with $y.item' }
{ my $y = 5; with do { $y } { $_ = 3 }; is $y, 3, 'with do { $y }' }
{ my %h = a => 1; with do { %h<a> } { $_ = 3 }; is-deeply %h, {a => 3}, 'with do { %h<a> }' }

{
    my $y = 5;
    my $r = do given do { $y } { $_ = 3; 9 };
    is $y, 3, 'given as an expression';
    is $r, 9, 'and its value';
}

{
    my $y = 5;
    dies-ok { given do { $y } -> $x { $x = 3 } }, 'a plain parameter is read-only';
    is $y, 5, 'and the variable stays';
    dies-ok { given do { 5 } { $_ = 3 } }, 'a value is no container';
}

sub set($x is rw) { $x = 3 }
{ my $y = 5; set(item($y)); is $y, 3, 'item($y) as an is rw argument' }
{ my @a = 1, 2; set(item(@a[0])); is-deeply @a, [3, 2], 'item(@a[0]) as an is rw argument' }
