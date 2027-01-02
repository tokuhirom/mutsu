use Test;

# Code in a regex of a sub changes the variable of the file, whichever variable
# of the name the callers have. No nearer variable can be meant, so the literal
# needs no closure (#26155).

plan 12;

my $n = 0;
sub count { "x" ~~ m/x { $n++ }/ }
sub anon  { my $r = / x { $n++ } /; "x" ~~ $r }
sub ask   { "x" ~~ m/x <?{ $n++; True }>/ }

sub with-own(&f) { my $n = 50; f(); $n }
for :&count, :&anon, :&ask -> (:key($name), :value(&f)) {
    $n = 0;
    is with-own(&f), 50, "$name: the variable of a caller stays";
    is $n, 1, "$name: the file's one is changed";
}

{
    my $n = 60;
    count;
    is $n, 60, 'a caller in a block of the file';
}
is $n, 2, '... changes the variable of the file too';

sub nearer { my $n = 5; "x" ~~ m/x { $n++ }/; $n }
is nearer(), 6, 'a variable of the sub is nearer';

sub call(&c) { c() }
sub nested { my $n = 5; "x" ~~ m/x { call({ $n = 75 }) }/; $n }
is nearer(), 6, '... and stays so';
is nested(), 75, 'a block in the code changes the variable of the sub';
is $n, 2, '... and not that of the file';
