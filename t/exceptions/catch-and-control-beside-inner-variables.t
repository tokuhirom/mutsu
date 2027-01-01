use Test;

# A CATCH or CONTROL runs where the exception is thrown. The names in it mean
# the variables of its own block, not those of the blocks around the throw.

plan 26;

sub thrower { die "x" }

{
    my $r = 0;
    { for 1, 2 { my $r = 1; die "x" }; CATCH { default { $r = 'ERR' } } }
    is $r, 'ERR', 'a change past a for body';
}
{
    my $r = 0;
    { if 1 { my $r = 1; die "x" }; CATCH { default { $r++ } } }
    is $r, 1, 'a change past an if body';
}
{
    my $r = 0;
    { while 1 { my $r = 5; thrower }; CATCH { default { $r++ } } }
    is $r, 1, 'a change past a while body, thrown in a sub';
}
{
    my $r = 0;
    { given 1 { my $r = 5; die "x" }; CATCH { default { $r++ } } }
    is $r, 1, 'a change past a given body';
}
{
    my $r = 0;
    { for 1 .. 3 { my $r = 1; die "x"; $r++; is $r, 2, 'the inner variable goes on' }; CATCH { default { $r++; .resume } } }
    is $r, 3, 'three changes by a handler that resumes';
}
{
    my $r = 0;
    { for 1 .. 3 { my $r = 1; warn "x" }; CONTROL { default { $r++; .resume } } }
    is $r, 3, 'the same for a CONTROL';
}
{
    my @a = 1, 2;
    { if 1 { my @a = 5; die "x" }; CATCH { default { @a.push(3) } } }
    is @a, (1, 2, 3), 'an array';
    my %h = a => 1;
    { if 1 { my %h = b => 5; die "x" }; CATCH { default { %h<c> = 3 } } }
    is %h.keys.sort, <a c>, 'a hash';
}
{
    my Int $i = 0;
    { { my Str $i = "a"; die "x" }; CATCH { default { $i = 3 } } }
    is $i, 3, 'the type of the inner variable does not count';
    lives-ok { $i = 4 }, 'nor afterwards';
}
{
    my $r = 0;
    my @seen;
    { if 1 { my $r = 1; (1, 2).map({ $r++; die "x" }).eager }; CATCH { default { @seen.push: $r; $r++ } } }
    is @seen, (0,), 'thrown in a .map block that changes the inner variable';
    is $r, 1, '... and the change';
}

# The variable belongs to the code around the routine.
my $outer = 0;
my @seen;
sub by-if    { if 1 { my $outer = 7; die "x" }; CATCH { default { @seen.push: $outer; $outer++ } } }
sub by-block { { my $outer = 7; die "x" }; CATCH { default { @seen.push: $outer; $outer++ } } }
sub by-for   { for 1, 2 { my $outer = 7; thrower }; CATCH { default { @seen.push: $outer; $outer++ } } }
by-if; by-block; by-for;
is @seen, (0, 1, 2), 'a handler in a sub reads the captured variable';
is $outer, 3, '... and changes it';

@seen = ();
$outer = 0;
sub warning { for 1, 2 { my $outer = 7; warn "x"; @seen.push: $outer }; CONTROL { default { @seen.push: $outer; $outer++; .resume } } }
warning;
is @seen, (0, 7, 1, 7), 'a CONTROL in a sub, and the inner variable after it';
is $outer, 2, '... with its changes';

@seen = ();
$outer = 0;
sub by-closure { if 1 { my $outer = 7; my &c = { $outer++; warn "x" }; c(); @seen.push: $outer }; CONTROL { default { @seen.push: $outer; $outer++; .resume } } }
by-closure;
is @seen, (0, 8), 'warned in a closure that changes the inner variable';
is $outer, 1, '... which the handler does not see';

# What the block changed before it threw is what the handler reads.
my $x = 1;
my @x = 1;
sub later { $x = 2; if 1 { my $outer = 7; @x.push: 2; die "x" }; CATCH { default { @seen = $x, @x.elems; $x = 3; @x.push: 3 } } }
later;
is @seen, (2, 2), 'the other variables are up to date in the handler';
is $x, 3, 'a scalar changed by it';
is @x, (1, 2, 3), 'an array changed by it';

{
    my $q = 1;
    my $r := $q;
    { if 1 { my $r = 2; die "x" }; CATCH { default { $r = 3 } } }
    is $q, 3, 'a bound variable';
}
{
    my $r = 0;
    my &c = { $r };
    { for 1, 2 { my $r = 1; die "x" }; CATCH { default { $r = 7 } } }
    is c(), 7, 'a variable that a closure holds';
}
