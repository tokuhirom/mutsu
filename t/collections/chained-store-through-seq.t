use Test;

# `$seq[0][0] = v` stores into the element the Seq hands out (#23418).
plan 18;

{ my $b = (1 .. 3).map({ [$_, 0] }); $b[0][0] = 5; is-deeply $b[0], [5, 0], 'a .map' }
{ my $b = (1 .. Inf).map({ [$_, 0] }); $b[1][1] = 5; is-deeply $b[1], [2, 5], 'an endless one' }
{ my $b = gather { take [1, 2]; take [3] }; $b[0][0] = 5; is-deeply $b[0], [5, 2], 'a gather' }
{ my @d = [1, 2], [3]; my $b = @d.values; $b[0][0] = 5; is-deeply @d, [[5, 2], [3]], '.values' }
{ my @d = { a => 1 }, { a => 2 }; my $b = @d.values; $b[0]<a> = 5; is-deeply @d, [{ a => 5 }, { a => 2 }], 'a key' }
{ my @d = [[1, 2],], [[3],]; my $b = @d.values; $b[0][0][1] = 5; is-deeply @d, [[[1, 5],], [[3],]], 'three levels' }
{ my %h = a => (1 .. 3).map({ [$_, 0] }); %h<a>[0][1] = 5; is-deeply %h<a>[0], [1, 5], 'a Seq in a hash' }
{ my $b = (1 .. 3).map({ [$_, 0] }); $b[0][0] += 5; is-deeply $b[0], [6, 0], '+=' }
{ my $b = (1 .. 3).map({ [$_, 0] }); $b[1][0]++; is-deeply $b[1], [3, 0], '++' }
{ my $b = (1 .. 3).map({ [$_, 0] }); $b[1][0, 1] = 7, 8; is-deeply $b[1], [7, 8], 'a slice' }

{ my @d = 1, 2, 3; my $b = @d.batch(2); $b[0][0] = 5; is-deeply @d, [5, 2, 3], '.batch' }
{ my @d = 1, 2, 3; my $b = @d.rotor(2); $b[0][1]++; is-deeply @d, [1, 3, 3], '.rotor' }

{
    my @d = [1, 2], [3];
    my $b = @d.values;
    throws-like { $b[5][0] = 5 }, X::Assignment::RO, 'past the end';
    is-deeply @d, [[1, 2], [3]], 'which changes nothing';
    my $n = (1 .. 3).Seq;
    throws-like { $n[0][0] = 5 }, X::Assignment::RO, 'an element that is a value';
    my $l = ((1, 2), (3, 4)).Seq;
    throws-like { $l[0][0] = 5 }, X::Assignment::RO, 'an immutable List';
}

{
    my Int @d = 1, 2, 3;
    my $b = @d.batch(2);
    throws-like { $b[0][0] = "x" }, X::TypeCheck, 'a typed array checks the value';
    is-deeply @d.List, (1, 2, 3), 'and keeps its own';
}
