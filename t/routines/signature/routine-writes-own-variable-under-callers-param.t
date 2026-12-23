use Test;

# A routine nested in another writes the enclosing routine's `my $x`. Whoever
# calls it may have a read-only parameter that is also spelled `$x`; that
# parameter is a different variable and must not make the write fail. A
# variable that is itself read-only stays read-only however it is reached.

plan 30;

sub swap($z is rw)    { $z = 'w' }
sub replace($z is raw) { $z = 'w' }

# Every write form, reached through a caller whose parameter is `$x`.
sub through-sub-param() {
    {
        my $x = 1; my sub g { $x++ }; my sub h($x) { g }; h(5);
        is $x, 2, '++';
    }
    {
        my $x = 1; my sub g { $x = 7 }; my sub h($x) { g }; h(5);
        is $x, 7, 'assignment';
    }
    {
        my $x = 1; my sub g { $x ~= 'b' }; my sub h($x) { g }; h(5);
        is $x, '1b', '~=';
    }
    {
        my $x = 'a'; my sub g { $x .= uc }; my sub h($x) { g }; h(5);
        is $x, 'A', '.=';
    }
    {
        my $x; my sub g { $x //= 2 }; my sub h($x) { g }; h(5);
        is $x, 2, '//=';
    }
    {
        my $x = 1; my sub g { $x = 9 if $x < 3 }; my sub h($x) { g }; h(5);
        is $x, 9, 'assignment under a statement modifier';
    }
    {
        my $x = 1; my sub g { ($x, my $z) = 5, 6 }; my sub h($x) { g }; h(3);
        is $x, 5, 'list assignment';
    }
    {
        my $x = 'ab'; my sub g { $x ~~ s/a/c/ }; my sub h($x) { g }; h(5);
        is $x, 'cb', '~~ s///';
    }
    {
        my $x = 'ab'; my sub g { s/a/c/ given $x }; my sub h($x) { g }; h(5);
        is $x, 'cb', 's/// given';
    }
    {
        my $x = 'ab'; my sub g { $_ = 'q' given $x }; my sub h($x) { g }; h(5);
        is $x, 'q', 'topic assignment under given';
    }
    {
        my $x = 'ab'; my sub g { $x.substr-rw(0, 1) = 'z' }; my sub h($x) { g }; h(5);
        is $x, 'zb', '.substr-rw';
    }
    {
        my $x = 'ab'; my sub g { swap($x) }; my sub h($x) { g }; h(5);
        is $x, 'w', 'passed to an `is rw` parameter';
    }
    {
        my $x = 'ab'; my sub g { replace($x) }; my sub h($x) { g }; h(5);
        is $x, 'w', 'passed to an `is raw` parameter';
    }
    {
        my $x = 'ab'; my sub g { my $y := $x; $y = 'k' }; my sub h($x) { g }; h(5);
        is $x, 'k', 'written through a bound name';
    }
}
through-sub-param;

# Every kind of caller that has a read-only `$x`.
sub through-blocks() {
    my $x = 0;
    my sub g { $x++ }
    for 5, 6 -> $x { g }
    is $x, 2, 'called from a `for` block';
    given 5 -> $x { g }
    is $x, 3, 'called from a `given` block';
    if 5 -> $x { g }
    is $x, 4, 'called from an `if` block';
    my $c = -> $x { g };
    $c(5);
    is $x, 5, 'called from a pointy block in a variable';
    my method m($x) { g }
    42.&m(5);
    is $x, 6, 'called from a method';
}
through-blocks;

sub counts-recursion() {
    my $x = 0;
    my sub note-it { $x++ }
    my sub walk($x) { note-it; walk($x - 1) if $x }
    walk(3);
    $x
}
is counts-recursion(), 4, 'called at every depth of a recursion';
is counts-recursion(), 4, '... and again in a second activation';

sub is-copy($x is copy) { my sub g { $x++ }; my sub h($x) { g }; h(8); $x }
is is-copy(1), 2, 'an `is copy` parameter of the enclosing routine is writable';

sub is-rw($x is rw) { my sub g { $x = 7 }; given 5 -> $x { g } }
my $v = 1;
is-rw($v);
is $v, 7, 'an `is rw` parameter of the enclosing routine is writable';

my $top = 'a';
sub top-write { $top .= uc }
sub top-caller($top) { top-write }
top-caller(3);
is $top, 'A', 'a file-scoped variable, `.=`';

# The caller's own parameter keeps its value and its mark.
sub callers-own() {
    my $x = 1;
    my sub g { $x = 7 }
    my sub h($x) { g; $x }
    is h(9), 9, "the caller's parameter keeps its value";
    my sub k($x) { g; $x = 3 }
    dies-ok { k(9) }, "the caller's parameter is still read-only after the call";
}
callers-own;

# Read-only variables stay read-only.
sub own-param($x)  { my sub g { $x = 7 };    g }
sub own-param2($x) { my sub g { $x ~= 'b' }; g }
sub own-bound      { my $x := 3; my sub g { $x = 7 }; g }
sub own-block      { for 3 -> $x { my sub g { $x = 7 }; g } }
dies-ok { own-param(3) },  'a captured read-only parameter: assignment';
dies-ok { own-param2(3) }, 'a captured read-only parameter: ~=';
dies-ok { own-bound() },   'a captured variable bound to a value';
dies-ok { own-block() },   'a captured block parameter';
