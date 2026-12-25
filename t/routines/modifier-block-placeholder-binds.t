use Test;

# `{ ... $^x ... } given V` calls the block with V, as `given V { ... $^x ... }`
# does: the placeholder is bound to the value and V is evaluated once.
plan 22;

my $v = [1, 2];
for 1 .. 2 -> $pass {
    my $g;
    { $g = $^x } given $v;  ok $g === $v, "given, pass $pass";
    { $g = $^x } with $v;   ok $g === $v, "with, pass $pass";
    { $g = $^x } if $v;     ok $g === $v, "if, pass $pass";
}
sub through($p) { my $g; { $g = $^x } with $p; $g === $p }
my @a = 1, 2;
ok through(@a), 'an array argument';
ok through(@a), '... twice';

my $calls = 0;
sub f($value) { $calls++; $value }
my @got;
{ @got.push: $^x } given f(5);
{ @got.push: $^x } with f(6);
{ @got.push: $^x } if f(7);
{ @got.push: $^x } unless f(0);
{ @got.push: $^x.raku } without f(Int);
is-deeply @got, [5, 6, 7, 0, 'Int'], 'each modifier hands over the tested value';
is $calls, 5, '... and evaluates it once';

@got = ();
unless 0 { @got.push: $^x }
if "" { } else { @got.push: $^x }
if 0 { } elsif Int { } else { @got.push: $^x.raku }
unless f(0) { @got.push: $^x }
is-deeply @got, [0, "", 'Int', 0], 'a written `unless` and `else` get the tested value too';

sub tail { unless 0 { $^x } }
is tail(), 0, '... as the value of a routine';
is (do { { $^x * 2 } given 4 }), 8, 'the value of a modified block';

{ $^x.push: 3 } given @a;
is-deeply @a, [1, 2, 3], 'the placeholder is the array itself';
{ $^x[0] = 9 } with @a;
is-deeply @a, [9, 2, 3], '... under `with` as well';

throws-like { { my $s = "$^a $^b" } given 5 }, Exception, message => /'Too few positionals'/,
    'a second placeholder has no value';
throws-like { { my $s = "$^a $^b" } unless 0 }, Exception, message => /'Too few positionals'/,
    '... under `unless`';

@got = ();
for 1 .. 3 { { next if $^x == 2; @got.push: $^x } given $_ }
is-deeply @got, [1, 3], 'next leaves the loop around the block';
@got = ();
{ my $q = $^x; @got.push: $q } given 1;
{ my $q = $^x; @got.push: $q } given 2;
is-deeply @got, [1, 2], 'two blocks with the same placeholder';

sub returns-out { { return $^x } with 4; 5 }
is returns-out(), 4, 'return in the block';
sub own { @got = (); @got.push: $^n if 1; @got[0] }
is own(7), 7, 'a placeholder in a plain modified statement is the routine\'s';
sub skipped { { return $^x } if 0; 5 }
is skipped(), 5, 'a block that is not called';
