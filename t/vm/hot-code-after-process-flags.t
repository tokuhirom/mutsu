use Test;

# Features that used to switch the compiled bodies off for the whole program
# now concern only the names and the code they touch (ADR-23783 D1). Each
# block runs hot code before and after such a feature appears, and reads the
# names the feature does concern.

plan 21;

sub plus-one($a) { $a + 1 }
sub hot($n) { my $s = 0; for ^$n -> $i { $s = $s + plus-one($i) }; $s }
constant N = 3000;
constant SUM = (1..N).sum;

is hot(N), SUM, 'a hot loop over a sub call';

# --- a twigil-less attribute
{
    class Bare {
        has $x is rw;
        has @a;
        method set($v) { $x = $v; self }
        method get { $x }
        method hot-count($n) { $x = 0; for ^$n -> $i { $x = $x + 1 }; $x }
        method through-raw { my sub f(\p) { $x = 'changed'; p }; $x = 'old'; f($x) }
        method push-all($n) { for ^$n -> $i { @a.push($i) }; @a.elems }
        method shadow { { my $x = 7; $x++; $x } }
    }
    my $o = Bare.new.set(5);
    is $o.get, 5, 'the attribute reads by its bare name';
    is $o.hot-count(N), N, 'a hot loop counts in it';
    is $o.get, N, 'and leaves the count in the object';
    is $o.through-raw, 'changed', 'a raw parameter reads the attribute it is bound to';
    is $o.push-all(N), N, 'an array attribute fills by its bare name';
    is $o.shadow, 8, 'a lexical of the same name is its own variable';
    is hot(N), SUM, 'the hot loop still answers';
    sub same-name($x) { my $s = 0; for ^N { $s = $s + $x }; $s }
    is same-name(2), 2 * N, 'a parameter spelled like the attribute';
}

# --- an atomic variable
{
    my atomicint $count = 0;
    for ^N -> $i { $count⚛++ }
    is $count, N, 'an atomicint counts in a loop';
    sub reads-it { my $s = 0; for ^100 -> $i { $s = $s + ⚛$count }; $s }
    is reads-it(), 100 * N, 'and is read from a loop in a routine';
    is hot(N), SUM, 'the hot loop still answers';
}

# --- operators
{
    sub infix:<plusplus>($a, $b) { $a + $b + 1 }
    is (1 plusplus 2), 4, 'an operator of a new name';
    is hot(N), SUM, 'the hot loop still answers';
    sub hot-op($n) { my $s = 0; for ^$n -> $i { $s = $s plusplus 1 }; $s }
    is hot-op(N), 2 * N, 'a hot loop over the new operator';
}
{
    sub infix:<+>($a, $b) { $a - $b }
    sub hot-own($n) { my $s = 0; for ^$n -> $i { $s = $s + 1 }; $s }
    is hot-own(N), -N, 'an own infix:<+> answers in the loops that see it';
}
is hot(N), SUM, 'and not in the others';

# --- a name looked up at run time elsewhere in the file
{
    class Point { has $.y is rw }
    sub stores($n) { my $p = Point.new(y => 0); for ^$n -> $i { $p.y = $i }; $p.y }
    is stores(N), N - 1, 'an attribute store in a hot loop';
    sub bump($v is rw) { $v++ }
    sub no-container { my $i := 5; bump($i) }
    throws-like { no-container() }, X::Parameter::RW,
        'one that nothing can rebind has none';
}

# --- a routine the running block declares, in a file that reads CALLER chains
{
    sub reads-outer { $CALLER::OUTER::tag // 'none' }
    my @got;
    for 1..3 -> $k {
        my $tag = $k;
        sub inner { $tag }
        @got.push(inner());
    }
    is-deeply @got, [1, 2, 3], 'a block routine called each time round sees its own block';
    sub code-param-taker(&plus-one) { plus-one(1) }
    is code-param-taker({ $_ * 10 }), 10, 'a &-parameter hides the routine of its name';
}
