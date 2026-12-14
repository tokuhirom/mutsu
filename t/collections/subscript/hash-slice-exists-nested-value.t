use Test;

# A key slice answers one `:exists` per key even when the first key holds a
# hash (#22277, ScaleVec's `.to-map<pitch-spaces chord-set>:exists`). Values
# are rakudo's.

plan 5;

my $n = { a => { x => 1 }, b => 2 };
is-deeply $n<a b>:exists, (True, True), 'item hash';
my %n = a => { x => 1 }, b => 2;
is-deeply %n<a b>:exists, (True, True), 'hash variable';
is-deeply %n<a x>:exists, (True, False), 'the second key is not looked up inside the first';
is-deeply %n<a b>:!exists, (False, False), 'negated';
my %h = a => { b => 1 };
ok %h{'a';'b'}:exists, 'a multidim path still walks into the nested hash';
