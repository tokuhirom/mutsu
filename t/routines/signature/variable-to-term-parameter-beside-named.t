use v6;
use Test;

# A variable given to a `\x` parameter of a call that also has named
# arguments, or that a closure closes over, is that variable's own container:
# a store through the parameter reaches it, and its type is checked.
# Every call is made several times, as the first one takes another path.

plan 46;

sub set(\h, :$n) { h = $n }
sub inc(\h, :$by = 1) { h += $by; h }
sub two(\a, \b, :$n) { (a, b) = (b, a); $n }
sub name(\h, :$n) { h.VAR.name }
sub typed(Int \h, :$n) { h = h + $n }
sub only-read(\h, :$n) { h ~ $n }
sub keep(\h, :$n) { -> { h++ } }
sub mix($p, \h, :$n, *@r) { h = "$p $n @r[]" }
sub term-of-term(\h, :$n) { set(h, :$n) }

# The caller's own variable.
{
    my $v = 0;
    for 1..4 -> $i { set($v, :n($i)); }
    is $v, 4, 'a store reaches the variable';
    my @seen;
    for ^4 { @seen.push(inc($v, :by(10))) }
    is @seen.join(' '), '14 24 34 44', 'each call sees the last store';
    is $v, 44, 'and so does the variable';
    inc($v) for ^3;
    is $v, 47, 'with the named argument omitted';
    is name($v, :n), '$v', 'the container is the variable';
    is only-read($v, :n('x')), '47x', 'a read';
    $v = 'later';
    is only-read($v, :n('x')), 'laterx', 'a read after a store of the caller';
}

# Two variables, and one given twice.
{
    my ($a, $b) = 1, 2;
    two($a, $b, :n) for ^3;
    is "$a $b", '2 1', 'two variables are swapped';
    sub both(\p, \q, :$n) { p = $n; q }
    is (both($a, $a, :n($_)) for ^3).join(' '), '0 1 2', 'one variable given twice';
}

# A typed variable.
{
    my Int $i = 5;
    typed($i, :n(2)) for ^3;
    is $i, 11, 'a typed variable';
    throws-like { set($i, :n('no')) }, X::TypeCheck::Assignment, 'its type is checked' for ^3;
    is $i, 11, 'and it keeps its value';
    my Str $s;
    dies-ok { typed($s, :n(1)) }, 'the type of the parameter is checked' for ^2;
}

# A variable of an enclosing scope.
{
    my $o = 0;
    my Int $t = 1;
    my &store = -> $x { set($o, :n($x)) };
    store($_) for 1..4;
    is $o, 4, 'a closure stores into a variable it closes over';
    my &positional = -> { sub (\h) { h++ }($o) };
    positional() for ^3;
    is $o, 7, 'the same without a named argument';
    sub deep() { -> { inc($o, :by(100)) }() }
    deep() for ^3;
    is $o, 307, 'from a closure in a routine';
    my &bad = -> { set($t, :n('no')) };
    throws-like { bad() }, X::TypeCheck::Assignment, 'the type of a closed-over variable' for ^3;
    is $t, 1, 'which keeps its value';
    my &names = -> { name($o, :n) };
    is names(), '$o', 'its name' for ^2;
}

# A variable of the same name in the calling routine is another one.
{
    my $same = 'outer';
    my &w = -> $x { set($same, :n($x)) };
    sub caller($same is copy) { w('stored'); $same }
    is caller('mine'), 'mine', 'the caller keeps its own variable' for ^3;
    is $same, 'stored', 'the closed-over one is stored into';
}

# Each run of a loop body has a variable of its own.
{
    my @subs;
    for ^3 -> $i { my $x = $i; @subs.push(-> { inc($x, :by(10)) }) }
    is @subs.map({ $_() }).join(' '), '10 11 12', 'first calls';
    is @subs.map({ $_() }).join(' '), '20 21 22', 'second calls';
}

# The parameter outlives the call.
{
    my $k = 0;
    my &f = keep($k, :n);
    f() for ^3;
    is $k, 3, 'a closure over the parameter';
}

# Read-only sources.
{
    sub ro($r, |c) { set($r, |c) }
    dies-ok { ro(5, :n(1)) }, 'a read-only parameter' for ^2;
    sub ro2($r) { set($r, :n(1)) }
    dies-ok { ro2(5) }, 'the same without a capture' for ^2;
    my $b := 5;
    dies-ok { set($b, :n(1)) }, 'a variable bound to a value' for ^2;
    dies-ok { set(5, :n(1)) }, 'a literal';
}

# Aliases, elements and other parameters.
{
    my $r = 1;
    my $s := $r;
    set($s, :n($_)) for 1..3;
    is "$r $s", '3 3', 'a bound variable stores into what it is bound to';
    my @a = 1, 2, 3;
    set(@a[1], :n($_)) for 7..9;
    is @a.join(' '), '1 9 3', 'an array element';
    my %h = a => 1;
    set(%h<a>, :n($_)) for 7..9;
    set(%h<new>, :n($_)) for 1..3;
    is %h.sort.map(*.kv.join('=')).join(' '), 'a=9 new=3', 'hash elements, a new one too';
    my $m;
    mix('p', $m, 1, 2, :n<n>) for ^2;
    is $m, 'p n 1 2', 'between other parameters';
    my $z = 0;
    term-of-term($z, :n($_)) for 1..3;
    is $z, 3, 'a parameter handed on';
}

# A multi.
{
    multi m(\h, :$n!) { h = $n }
    multi m(\h) { h++ }
    my $v = 0;
    m($v, :n(5)) for ^3;
    is $v, 5, 'a multi with a named parameter';
    m($v) for ^3;
    is $v, 8, 'and without';
}
