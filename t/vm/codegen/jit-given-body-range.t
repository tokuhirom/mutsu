use Test;

# A routine whose body holds a `with`/`given` or a `do` block runs natively
# once hot: the compound op is one JIT step that runs its body and resumes at
# its end, and a body with no `when`/`default` runs as a range of its own,
# which is compiled too. Every result must equal the interpreter's -- the
# body's value, `$_` aliasing, control flow leaving the body, and a `when`
# body, which keeps the per-op loop.

plan 9;

# `with` dispatch over many types, as JSON::Fast's `jsonify` does.
sub kind(\obj) {
    with obj {
        if $_ ~~ Bool { 'bool' }
        elsif $_ ~~ Int { 'int:' ~ ($_ + 1) }
        elsif $_ ~~ Str { 'str:' ~ .chars }
        else { 'other' }
    }
    else { 'undef' }
}
my @kinds = (True, 41, 'abc', 1.5, Any);
my @got = (^300).map({ kind(@kinds[$_ % 5]) });
is-deeply @got.unique.List, ('bool', 'int:42', 'str:3', 'other', 'undef'),
    'a hot `with` body answers every branch';

# The body writes through `$_` to the topic's variable.
sub bump() {
    my $x = 0;
    for ^5 { given $x { $_ = $_ + 2 } }
    $x
}
is-deeply (^300).map({ bump() }).unique.List, (10,), 'a hot `given` body writes back through `$_`';

# `return`, `next` and an exception leave the body.
sub early(\v) {
    with v { return 'early' if $_ > 5; 'late' }
}
is-deeply (^300).map({ early($_ % 10) }).unique.sort.List, ('early', 'late'),
    '`return` from a hot `with` body';

sub skip-odd() {
    my @kept;
    for ^10 -> $i { given $i { next if $_ % 2; @kept.push($_) } }
    @kept.join(',')
}
is-deeply (^300).map({ skip-odd() }).unique.List, ('0,2,4,6,8',), '`next` from a hot `given` body';

sub boom(\v) {
    with v { die "bad $_" if $_ == 3; $_ }
}
my $caught = 0;
for ^300 { try { boom($_ % 4) }; $caught++ if $! }
is $caught, 75, 'an exception from a hot `with` body';

# A `when` body keeps the per-op loop and still stops at the first match.
sub classify(\v) {
    given v {
        when Int { 'int' }
        when Str { 'str' }
        default { 'other' }
    }
}
is-deeply (^300).map({ classify((1, 'a', 2.5)[$_ % 3]) }).unique.List, ('int', 'str', 'other'),
    'a hot `given` with `when` clauses';

# A `do` block in a hot routine.
sub with-do(\v) { my $r = do { my $y = v * 2; $y + 1 }; $r }
is-deeply (^300).map({ with-do($_ % 3) }).unique.List, (1, 3, 5), 'a `do` block in a hot routine';

# A nested `given` modifier inside a hot `with` body (JSON::Fast's Rat arm).
sub rat-str(\v) {
    my @out;
    with v { @out.push(.contains('.') ?? $_ !! "$_.0") given .Str }
    @out[0]
}
is-deeply (^300).map({ rat-str((1.5, 2)[$_ % 2]) }).unique.List, ('1.5', '2.0'),
    'a `given` modifier nested in a hot `with` body';

# `$_` after the body is the enclosing topic again.
sub topic-restored() {
    my @seen;
    for <a b> { with 42 { }; @seen.push($_) }
    @seen.join
}
is-deeply (^300).map({ topic-restored() }).unique.List, ('ab',), 'the outer `$_` is restored after a hot `with`';
