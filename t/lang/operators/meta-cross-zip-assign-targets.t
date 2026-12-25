use Test;

# `X=` and `Z=` assign through the containers the left side lists.

plan 26;

{ my $x = 1; $x X= 3; is-deeply $x, 3, '$x X= 3 assigns the value' }
{ my $x = 1; my $r = ($x X= 3, 4).eager.List; is-deeply ($x, $r), (4, (3, 4)), '... and gives each result' }
{ my $x = 1; $x Z= 3, 4; is-deeply $x, 3, '$x Z= takes the first value' }
{ my $x = 1; my $y := $x; $y X= 3; is $x, 3, 'a bound name' }
{ my @a = 1, 2; @a X= 3, 4; is-deeply @a, [4, 4], '@a X= keeps the length' }
{ my @a = 1, 2; is-deeply (@a X= 3, 4).List, (3, 4, 3, 4), '... and gives a result per pair' }
{ my @a = 1, 2; @a X= (); is-deeply @a, [1, 2], 'an empty right side assigns nothing' }
{ my @a = 1, 2; my $r := @a[0]; @a Z= 9, 8; is $r, 9, 'Z= keeps the element containers' }
{ my @a = 1, 2, 3; is-deeply (@a Z= 7, 8).List, (7, 8), 'Z= gives a result per pair' }
{ my @a = 1..3; @a Z= 9 xx *; is-deeply @a, [9, 9, 9], 'an endless right side' }
{ my @a = [1, 2], [3, 4]; my $i = @a[0]; @a Z= [5, 6], [7, 8]; is-deeply $i, $[1, 2], 'an element is replaced, not filled' }
{ my ($a, @b) = 1, 2, 3; ($a, @b) X= 5; is-deeply ($a, @b), (5, [5]), 'an array target is assigned whole' }
{ my @a = 1, 2; my @b = 3, 4; (@a, @b) X+= 1; is-deeply (@a, @b), ([3], [3]), '(@a, @b) X+= 1' }
{ my ($a, $b) = 1, 2; ($a, $b) Z+= 5, 6; is-deeply ($a, $b), (6, 8), '($a, $b) Z+= 5, 6' }
{ my @a = 1, 2; for @a { $_ X= 3 }; is-deeply @a, [3, 3], 'the topic aliases the element' }
{ my int @a[2;2]; @a Z= 1, 2, 3, 4; is @a[1;1], 4, 'a native shaped array' }

for '%h X= 3', '%h Z= 3', '%h Zmin= 3', '%h X,= 3', '%h X||= 3', '%h Z//= 3', '%h X~= "b"' -> $code {
    throws-like "my %h = a => 1; ($code).eager", X::Assignment::RO, $code,
        message => /'immutable Pair'/;
}

{ my %h; lives-ok { (%h X= 3).eager }, 'an empty hash has nothing to assign' }
{ my %h = a => 1; %h X= (); is-deeply %h, { a => 1 }, 'an empty right side leaves the hash' }
{ my %h = a => 1, b => 2; %h.values X= 3; is-deeply %h, { a => 3, b => 3 }, '%h.values' }
