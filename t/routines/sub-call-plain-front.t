use Test;

# ADR-23021: a plain positional call that has run through the ordinary path
# once runs its callee's kernel or TRIR body directly afterwards. Every
# change the ordinary path would notice must still reach the call.

plan 12;

sub add($a, $b) { $a + $b }
sub cat($a, $b) { $a ~ $b }

# Warm the sites past the kernel threshold, then check plain results.
my $acc = 0;
$acc = add($acc, 1) for ^500;
is $acc, 500, 'a kernel-bodied sub called many times from one site';

my $s = '';
$s = cat($s, 'x') for ^300;
is $s.chars, 300, 'a TRIR-bodied sub called many times from one site';

# A wrap between two calls from the same site reaches the wrapper.
{
    my @seen;
    sub w($x) { $x * 2 }
    for ^3 -> $i {
        @seen.push: w($i + 1) for ^200;
        if $i == 1 { &w.wrap(-> $x { callsame() + 1000 }) }
    }
    is @seen[199], 2, 'before the wrap';
    is @seen[599], 1006, 'after the wrap the wrapper runs';
}

# A lexical sub of the same name in an enclosing block, called alternately
# with the global one from two sites.
{
    sub twice($x) { $x * 2 }
    my @r;
    for ^300 -> $i {
        @r.push: twice($i);
        {
            my sub twice($x) { $x * 3 }
            @r.push: twice($i);
        }
    }
    is @r[598], 598, 'the global sub at its own site';
    is @r[599], 897, 'the lexical sub at the inner site';
}

# Arguments the kernel cannot take.
is add(1.5, 2), 3.5, 'a Rat argument after the site went plain';
ok add(2 | 3, 10) == 13, 'a junction argument auto-threads';
is cat('a', :b<c>.value), 'ac', 'a Pair-derived value';

# A kernel bail (Int overflow into a big Int) on a hot site.
my $big = 0;
$big = add($big, 2**62) for ^4;
is $big, 2**64, 'a kernel that overflows bails to the ordinary path';

# An error inside the callee reports its own line.
sub boom($x) { die "boom $x" if $x == 299; $x }
my $line;
for ^300 -> $i {
    CATCH { default { $line = .backtrace[0].line; .resume } }
    boom($i);
}
ok $line.defined, 'an error inside a plain-called sub is caught';

# A routine wrapped through EVAL is seen by the next call from a hot site.
sub ev($x) { $x + 1 }
my @ev;
for ^2 -> $round {
    @ev.push: ev(1) for ^200;
    EVAL '&ev.wrap(-> $x { callsame() + 100 })' if $round == 0;
}
is-deeply (@ev[199], @ev[399]), (2, 102), 'a wrap made by EVAL reaches the hot site';
