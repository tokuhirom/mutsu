use Test;

# Reads of a Seq that has not run yet, or that was used up (#24369).

plan 32;

# A list that holds a Seq that has not run.
ok ((1, 2).map(* + 1), 5) ~~ ((2, 3).Seq, 5), 'an unread .map in the topic';
ok ((2, 3), 5) ~~ ((1, 2).map(* + 1), 5), 'in the matcher';
ok [(1, 2).map(* + 1),] ~~ [(2, 3),], 'in an array';
ok (1, ((1, 2).map(* + 1), 3)) ~~ (1, ((2, 3), 3)), 'deeper';
ok ((gather { take 1 }), 2) ~~ ((1,), 2), 'a gather';
nok ((1, 2).map(* + 1), 5) ~~ ((2, 4), 5), 'other values do not match';
nok ((1..*).map(* + 1), 1) ~~ ((1, 2), 1), 'an endless one does not match';
{
    my $runs = 0;
    ok ((1, 2).map({ $runs++ }), 1) ~~ (Seq, 1), 'a type as the matcher';
    is $runs, 0, 'does not run it';
}

# A used-up Seq has no elements to show.
sub used-up { my \s = (1, 2).map({ $_ }); s.List.elems; s }
{
    my \s = used-up;
    throws-like { s.gist }, X::Seq::Consumed, '.gist';
    throws-like { (s, 1).gist }, X::Seq::Consumed, '.gist of a list';
    throws-like { %(a => s).gist }, X::Seq::Consumed, '.gist of a hash';
    throws-like { (a => s).gist }, X::Seq::Consumed, '.gist of a pair';
    throws-like { (s, 1).Str }, X::Seq::Consumed, '.Str of a list';
    throws-like { ~(s, 1) }, X::Seq::Consumed, 'prefix ~';
    throws-like { join('-', s, 1) }, X::Seq::Consumed, 'join';
    throws-like { say s }, X::Seq::Consumed, 'say';
    throws-like { print (s, 1) }, X::Seq::Consumed, 'print';
    is s.raku, 'Seq.new()', '.raku';
    my $item = (1, 2).Seq;
    $item.List.elems;
    is $item.raku, '$(Seq.new())', '.raku of an itemized one';
}

# `for` takes the iterator.
{
    my \s = (1, 2).Seq;
    my @seen = do for s { $_ };
    is @seen, [1, 2], 'the loop sees the elements';
    throws-like { s.elems }, X::Seq::Consumed, 'and uses the Seq up';
}
{
    my \s = 'a b'.words;
    for s { last }
    throws-like { s.gist }, X::Seq::Consumed, 'also a loop that stops';
}
{
    my \s = gather { take 1; take 2 };
    for s { }
    throws-like { s.gist }, X::Seq::Consumed, 'a gather';
}
{
    my \s = (1, 2).Seq;
    s.cache;
    for s { }
    is s.gist, '(1 2)', 'a cached Seq stays readable';
}
{
    my \s = gather { take 1; take 2 };
    s.cache;
    for s { }
    is s.gist, '(1 2)', 'so does a cached gather';
}
{
    my \s = (1, 2).map({ $_ });
    is s.gist, '(1 2)', 'a .gist caches the Seq';
    for s { }
    is s.gist, '(1 2)', 'so a loop does not use it up';
}
{
    my $s = (1, 2).Seq;
    my $n = 0;
    for $s { $n++ }
    is $n, 1, 'an itemized Seq is one iteration';
    is $s.elems, 2, 'and is not used up';
}
{
    my @a = 1, 2;
    my \s = @a.values;
    for s { $_++ }
    is @a, [2, 3], 'the loop binds the containers of the Seq';
    throws-like { s.elems }, X::Seq::Consumed, 'and uses it up';
}
