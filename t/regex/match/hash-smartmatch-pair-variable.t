use Test;

# %h ~~ (key => $matcher): the value may be held by a variable, and a key that
# is not there has the value Any.

plan 8;

my %h = c => Any, d => Int, a => 5;
my $undefined = !*.defined;
my $big = * > 3;
my $range = 1..9;
my $regex = /5/;
ok  %h ~~ (c => $undefined), 'a WhateverCode in a variable';
nok %h ~~ (a => $undefined), 'and one that says no';
ok  %h ~~ (a => $big), 'another';
ok  %h ~~ (a => $range), 'a Range in a variable';
ok  %h ~~ (a => $regex), 'a Regex in a variable';
ok  %h ~~ Pair.new('d', $undefined), 'Pair.new';
ok  %h ~~ (missing => Any), 'a missing key is Any';
nok %h ~~ (missing => Int), 'and no Int';
