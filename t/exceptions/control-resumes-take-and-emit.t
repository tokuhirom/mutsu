use Test;

# A CONTROL handler runs where the `take` or `emit` is, so `.resume` goes on
# from there, whatever loop or routine it is in (#23981).

plan 21;

my @log;
sub log($x) { @log.push($x) }
sub logged() { my $s = @log.join(' '); @log = (); $s }

{ for 1..2 { take 1; log 'after' }; CONTROL { when CX::Take { log 'take'; .resume } } }
is logged, 'take after take after', 'in a `for`';
{ my $i = 0; while $i++ < 2 { take 1; log 'after' }; CONTROL { when CX::Take { log 'take'; .resume } } }
is logged, 'take after take after', 'in a `while`';
{ sub f { take 1; log 'f' }; f(); log 'y'; CONTROL { when CX::Take { log 'take'; .resume } } }
is logged, 'take f y', 'in a sub';
{ (1..3).map({ take $_; 1 }).sink; log 'end'; CONTROL { when CX::Take { log 'take'; .resume } } }
is logged, 'take take take end', 'in a `.map` block';
{ for 1..2 { emit 1; log 'after' }; CONTROL { when CX::Emit { log 'emit'; .resume } } }
is logged, 'emit after emit after', '`emit` in a `for`';
{ sub f { emit 1; log 'f' }; f(); log 'y'; CONTROL { default { log .^name; .resume } } }
is logged, 'CX::Emit f y', '`emit` in a sub, taken by `default`';
{ for 1..2 { take 1; next if True; log 'no' }; CONTROL { when CX::Take { log 'take'; .resume } } }
is logged, 'take take', 'a `next` after it still works';

{ my $x = (take 5); log $x; CONTROL { when CX::Take { .resume } } }
is logged, '5', 'the resumed `take` has its value';
sub g { my $n = 0; { for 1..3 { take $_; $n += 10 }; CONTROL { when CX::Take { $n++; .resume } } }; $n }
is g(), 33, 'the handler and the body share a variable';

# Without `.resume` the block ends.
{ sub f { take 1; log 'no' }; f(); log 'no'; CONTROL { when CX::Take { log 't' } } }
is logged, 't', 'a handler that does not resume ends its block';

# Only a handler nearer than the gather sees the take.
{
    my @r = gather { take 1; take 2 };
    is-deeply @r, [1, 2], 'a gather inside the block collects';
    CONTROL { when CX::Take { log 'take'; .resume } }
}
is logged, '', '... and the handler saw nothing';
is-deeply (gather { { for 1..3 { take $_ }; CONTROL { when CX::Take { log 'c'; .resume } } }; take 9 }).List,
    (9,), 'a handler inside the gather discards';
is logged, 'c c c', '... every one of them';
is-deeply (gather { { for 1..3 { take $_ }; CONTROL { when CX::Warn { .resume } } }; take 9 }).List,
    (1, 2, 3, 9), 'a handler for something else does not';
is-deeply (gather { { for 1..3 { my $x = (take $_); log $x }; CONTROL { when CX::Take { .resume } } }; take 9 }).List,
    (9,), '`take` in an expression too';
is logged, '1 2 3', '... which goes on with the value';
is-deeply (gather { { for 1..2 { take $_ }; CONTROL { log 'x'; .resume } }; take 9 }).List,
    (9,), 'a CONTROL block without `when`';
is logged, 'x x', '... runs each time';

{
    { take 1; log 'a'; CONTROL { when CX::Take { log 'in'; .rethrow } } }
    log 'b';
    CONTROL { when CX::Take { log 'out'; .resume } }
}
is logged, 'in out a b', '`.rethrow` goes to the next handler out';
{
    { take 1; log 'a'; CONTROL { when CX::Warn { .resume } } }
    log 'b';
    CONTROL { when CX::Take { log 'out'; .resume } }
}
is logged, 'out a b', 'a handler that does not match is passed by';
