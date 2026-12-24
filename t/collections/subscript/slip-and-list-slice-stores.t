use Test;

# The elements of a Slip are stored to as a List's: through the container an
# element has of its own, and refused when it has none (#23277).

{ my @a = 1, 2; my $s = @a.Slip; $s[0] = 7; is-deeply @a, [7, 2], '$s[0] = 7 on a Slip'; isa-ok $s, Slip }
{ my @a = 1, 2; my $s = @a.Slip; $s[0]++; ++$s[1]; is-deeply @a, [2, 3], '++ on elements of a Slip' }
{ my @a = 1, 2; my $s = @a.Slip; $s[0] += 5; $s[1] .= succ; is-deeply @a, [6, 3], '+= and .=' }
{ my @a = 1, 2; my $s = @a.Slip; $s[*-1] = 5; is-deeply @a, [1, 5], '$s[*-1] = 5' }
{ my @a = 1, 2; my $s = @a.Slip; $s[0, 1] = 5, 6; is-deeply @a, [5, 6], 'a slice of a Slip' }
{ my @a = 1, 2; my $s = @a.Slip; $s[*] = 5, 6; is-deeply @a, [5, 6], '$s[*] on a Slip' }
{ my @a = 1, 2; my $s = @a.Slip; ($s[0], $s[1]) = 8, 9; is-deeply @a, [8, 9], 'a list of elements' }
{ my @a = 1, 2; my $s = @a.Slip; my $b := $s[1]; $b = 7; is-deeply @a, [1, 7], ':= to an element' }
{ my @a = 1, 2; my \s = @a.Slip; s[0] = 9; s[1]++; is-deeply @a, [9, 3], 'a sigilless Slip' }
{ my @a = 1, 2; my @s := @a.Slip; @s[0] = 9; is-deeply @a, [9, 2], 'a Slip bound to an @ variable' }
{ my @a = [1, 2], 3; my $s = @a.Slip; $s[0][1] = 9; is-deeply @a, [[1, 9], 3], 'an element of an element' }
{ my @a = 1, 2; my %h = x => @a.Slip; %h<x>[0] = 9; is-deeply @a, [9, 2], 'a Slip in a hash' }
{ my @a = 1, 2; sub f($l) { $l[0] = 9 }; f(@a.Slip); is-deeply @a, [9, 2], 'a Slip argument' }
{ my @a = 1, 2; @a.Slip[0] = 9; is-deeply @a, [9, 2], '@a.Slip[0] = 9' }
{ my @a = 1, 2; my $s = @a.Slip; ok $s[1]:exists, ':exists'; nok $s[2]:exists, ':exists past the end' }
throws-like { my $s = slip(1, 2); $s[0] = 5 }, X::Assignment::RO, message => /'immutable Slip ((1 2))'/;
throws-like { my $s = Empty; $s[0] = 5 }, X::Assignment::RO, message => /'immutable Slip'/;
throws-like { my @a = 1, 2; my $s = @a.Slip; $s[5] = 5 }, X::Assignment::RO;
throws-like { my @a = 1, 2; my $s = @a.Slip; $s[0]:delete }, X::AdHoc, message => /'remove elements from a Slip'/;

my @outer = 1, 2;
my $outer = @outer.Slip;
sub store-outer { $outer[0] = 9 }
store-outer();
is-deeply @outer, [9, 2], 'from a routine, on a variable of the program';
isa-ok $outer, Slip;

class Holder {
    has $.s is rw;
    has $!p;
    method private(@a) { $!p = @a.Slip; $!p[0] = 9; $!p[1]++ }
}
{ my @a = 1, 2; Holder.new.private(@a); is-deeply @a, [9, 3], 'a private attribute' }
{ my @a = 1, 2; my $o = Holder.new(s => @a.Slip); $o.s[0] = 9; $o.s[1]++; is-deeply @a, [9, 3], 'an accessor' }

# A slice of a list stores into the containers its elements have.
{ my @a = 1, 2; my $l = (|@a, 3); $l[0, 1] = 5; is @a[0], 5; nok @a[1].defined, 'an element without a value gets the default' }
{ my @a = 1, 2; my $l = (|@a, 3); dies-ok { $l[0, 2] = 5, 6 }, 'a bare element refuses'; is-deeply @a, [5, 2], 'the elements before it are stored' }
{ my @a = 1, 2; my $l = (|@a,); is ($l[^2] = 5, 6, 7).elems, 2, 'the value is the elements' }
{ my @a = 1, 2; my $l = (|@a,); $l[0 .. *] = 5, 6, 7; is-deeply @a, [5, 6], '[0 .. *]' }
{ my @a = 1, 2; my $l = (|@a,); $l[lazy 0 .. 5] = 7, 8, 9; is-deeply @a, [7, 8], 'a lazy range' }
{ my @a = 1, 2; my $l = (|@a,); $l[*-1, 0] = 5, 6; is-deeply @a, [6, 5], '[*-1, 0]' }
{ my @a = 1, 2; my $l = (|@a,); $l[0, 1] = @a.reverse; is-deeply @a, [2, 1], 'values read before the first store' }
{ my @a = 1, 2; my @l := (|@a,); @l[1, 0] = 7, 8; is-deeply @a, [8, 7], 'a list bound to an @ variable' }
{ my ($x, $y) = 1, 2; my $l = ($x, $y); $l[0, 1] = 7, 8; is "$x $y", "7 8", 'a list of variables' }
{ my @a = 1, 2; (|@a,)[1, 0] = 7, 8; is-deeply @a, [8, 7], 'a list literal with a slip' }
{ my $x = 0; my @a = 1, 2; (|@a, $x)[1] = 9; is "@a[] $x", "1 9 0", 'a slip shifts the positions' }
{ my ($x, $y) = 1, 2; ($x, $y)[*-1] = 5; is "$x $y", "1 5", '($x, $y)[*-1]' }
{ my ($x, $y) = 1, 2; ($x, $y)[0,] = 5, 6; is "$x $y", "5 2", '($x, $y)[0,]' }
{ my @a = 1, 2; my @b = 3, 4; (@a[0], @b[1])[0, 1] = 8, 9; is "@a[] @b[]", "8 2 3 9", 'elements of arrays' }
{ my @a = 1, 2; (@a.map({ $_ }))[*] = 7, 8; is-deeply @a, [7, 8], '(@a.map(...))[*]' }
{ my @a = 1, 2; my $s = @a.map({ $_ }); $s[*] = 7, 8; is-deeply @a, [7, 8], 'a Seq in a variable' }
{ my @a = 1, 2; my $s = @a.values; $s[*-1] = 7; is-deeply @a, [1, 7], '[*-1] of a Seq' }
throws-like { my Int @a = 1, 2; my $l = (|@a,); $l[0, 1] = "a", 6 }, X::TypeCheck, 'the element type is checked';

done-testing;
