use Test;

# `$obj.clone` on a plain object is answered ahead of the built-in rows
# (`vm_clone_lane.rs`). Everything that gives `clone` another meaning, or a
# twiddle another value, must still count.

plan 18;

class P { has $.a is rw; has @.b; has %.h; has Int $.n where { $_ < 10 } = 1 }

{
    my $p = P.new(a => 1, b => [1, 2], h => {k => 1});
    my $c = $p.clone;
    nok $c === $p, 'the clone is another object';
    is $c.a, 1, 'with the same values';
    $c.a = 2;
    is $p.a, 1, 'and a scalar of its own';
    $c.b.push(3);
    is $p.b.elems, 3, 'without twiddles an array is shared';
    my $v = 5;
    my $t = $p.clone(:a($v), :b[7]);
    $v = 6;
    is $t.a, 5, 'a twiddle from a variable is a copy';
    is-deeply $t.b, [7], 'an array twiddle';
    is $p.b.elems, 3, 'leaves the original alone';
    my %o = a => 8;
    is $p.clone(|%o).a, 8, 'slipped twiddles';
    my $a = 9;
    is $p.clone(:$a).a, 9, 'a twiddle named by its variable';
    throws-like { $p.clone(:n<x>) }, X::TypeCheck::Assignment, 'a typed twiddle is checked';
    dies-ok { $p.clone(:n(11)) }, 'and so is its where clause';
}
{
    class Q { has $.a; method clone { 'mine' } }
    is Q.new.clone, 'mine', 'a clone method of the class wins';
    class S is Q { }
    is S.new.clone, 'mine', 'an inherited one too';
    class T { has $.a; method clone(*%t) { nextwith(|%t, :a(42)) } }
    is T.new(a => 1).clone.a, 42, 'which may call the built-in one';
    class U { has $.clone = 'attr' }
    is U.new.clone, 'attr', 'an accessor of the name wins';
}
{
    my $p = P.new(a => 1);
    is $p.clone.clone.a, 1, 'a clone of a clone';
    is $p.?clone.a, 1, 'an optional call';
    is $p."clone"().a, 1, 'a quoted name';
}
