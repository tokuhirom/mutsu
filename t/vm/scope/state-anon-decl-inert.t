use Test;

# An anonymous `state $` that nothing can reach by name skips its
# declaration step (`SetVarDynamic`) entirely (#7573). These pin that the
# variable still persists, still re-initializes per block clone, and still
# accepts writes under a readonly topic.

plan 15;

# In a loop body: one variable for every iteration.
{
    my @seen;
    for ^4 { @seen.push: $++ }
    is @seen.join(','), '0,1,2,3', 'anonymous state counts across loop iterations';
}

# A loop body run again is a fresh clone: its anonymous state restarts.
{
    sub run-loop() { my @s; for ^3 { @s.push: ++$ }; @s.join(',') }
    is run-loop(), '1,2,3', 'first run of the loop';
    is run-loop(), '1,2,3', 'a re-entered loop restarts its anonymous state';
}

# In a routine: persists across calls, including from a hot loop.
{
    sub foo() { $ = 42 }
    my $r;
    for ^500 { $r = foo() }
    is $r, 42, 'assigned anonymous state returns its value';
    sub counter() { $++ }
    counter() for ^10;
    is counter(), 10, 'anonymous state in a routine persists across calls';
}

# Under a readonly topic, the anonymous state is still writable.
{
    my @out;
    for 1, 2, 3 { $ = $_; @out.push: $_ * 2 }
    is @out.join(','), '2,4,6', 'anonymous state assignment under a readonly topic';
    sub w() { $ = 7 }
    my @r = (1, 2).map({ w() });
    is @r.join(','), '7,7', 'routine anonymous state written from a map block';
}

# Two anonymous state variables in one body stay separate.
{
    sub two() { ($++, $ += 10) }
    two() for ^2;
    is two().join(','), '2,30', 'two anonymous states in one routine stay apart';
}

# A closure over a loop body with anonymous state.
{
    my @c;
    for ^3 { @c.push: { $++ } }
    @c[0]() for ^2;
    is @c[0](), 2, 'anonymous state inside a closure created in a loop';
}

# A routine whose only local is such a variable runs in its caller's env:
# the caller's lexicals and match state stay as they were.
{
    my $x = 5;
    'abc' ~~ /b/;
    sub only-anon() { $ = 99 }
    only-anon() for ^3;
    is $x, 5, 'a caller lexical is untouched';
    is ~$/, 'b', "the caller's match state is untouched";
    sub only-anon-dies() { $ = 1; die 'boom' if $++ > 0 }
    try only-anon-dies() for ^3;
    is $x, 5, 'a dying call leaves the caller lexical alone';
}

# The steady-state guard skips the init op; a first execution, a recursive
# call and a re-entered loop still see the right variable.
{
    sub depth($n) { my $c = $++; $n ?? depth($n - 1) !! $c }
    is depth(3), 3, 'anonymous state shared by recursive activations';
    sub hot() { my $s = 0; for ^300 { $s += $++ }; $s }
    is hot(), 44850, 'a hot loop body counts through the skipped init';
    is hot(), 44850, '... and restarts when the loop is re-entered';
}
