use v6;
use Test;

# `Any` declares `push`, `append`, `unshift` and `prepend` for an undefined
# invocant only: a defined one that has none of its own matches no candidate.

plan 12;

class A { }
class Own { method push(|c) { 'own ' ~ c.elems } }
class Holder { has @.items handles <push elems> }

for (push => 'Seq'), (append => 'Seq'), (unshift => 'Seq'), (prepend => 'Seq') -> (:key($method), :value($type)) {
    throws-like { (1 ... 3)."$method"(4) }, X::Multi::NoMatch,
        message => /"caller $method" '(' $type ':D: Int:D)' .* 'Any:U \SELF:: |values'/,
        "$method on a $type";
}
throws-like { my @a; push @a, 1 ... 3 }, X::Multi::NoMatch, message => /'push(Seq:D: )'/, 'a sequence takes the comma list';
throws-like { Date.new(2020, 1, 1).push(4) }, X::Multi::NoMatch, message => /'push(Date:D: Int:D)'/, 'a Date';
throws-like { A.new.push(4) }, X::Multi::NoMatch, message => /'push(A:D: Int:D)'/, 'a user class';
throws-like { %(a => 1).unshift(4) }, X::Multi::NoMatch, message => /'unshift(Hash:D: Int:D)'/, 'a Hash has no unshift';
is Own.new.push(1, 2), 'own 2', 'a method of the class';
my $h = Holder.new;
$h.push(1);
is $h.elems, 1, 'a delegated one';
my $any;
$any.push(1);
is-deeply $any, [1], 'an undefined invocant';
is-deeply {a => 1}.push('b' => 2), {a => 1, b => 2}, 'a Hash has a push';
