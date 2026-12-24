use Test;

plan 6;

# Two character classes between anchors are one class, not a subrule call with
# arguments (#23455).
ok 'a' ~~ / ^ <+:L +:N> $ /, 'a letter';
ok '7' ~~ / ^ <+:L +:N> $ /, 'a digit';
nok '-' ~~ / ^ <+:L +:N> $ /, 'neither';
nok 'ab' ~~ / ^ <+:L +:N> $ /, 'one character only';
ok '-' ~~ / ^ <-:L -:N> $ /, 'negated classes';
my $r = / ^ <+:L +:N> $ /;
ok 'b' ~~ $r, 'through a variable';
