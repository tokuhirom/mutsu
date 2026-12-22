use Test;

# A method declaring a plain `*@args` binds it on the method fast path; every
# shape must bind what the general binder does (ADR-22989).

class C {
    has @!last;
    method all(*@a) { @a }
    method lead($x, *@a) { "$x|{@a.join(',')}|{@a.elems}" }
    method named(*@a, :$k = 7) { "{@a.join(',')}|$k" }
    method rest(*@a, *%h) { "{@a.join(',')}|{%h.sort.map({ .key ~ '=' ~ .value }).join(',')}" }
    method mutate(*@a) { @a[0] = 99; @a.push(5); @a.elems }
    method bump(*@a) { @a[0]++; @a[0] }
    method keep(*@a) { @!last = @a; @a[0] = 'x'; @!last }
    method closure(*@a) { -> { @a.join('-') } }
    method again(*@a) { @a.elems > 3 ?? @a.join(',') !! self.again(|@a, @a.elems) }
    method defer(*@a) { "C:{@a.elems}" }
    multi method ev(*@args, :$signs = Whatever) { @args.elems ~ ':' ~ $signs.raku }
    multi method ty(Int $x, *@r) { "int {@r.elems}" }
    multi method ty(Str $x, *@r) { "str {@r.elems}" }
}
class D is C {
    method defer(*@a) { "D:{@a.elems} " ~ callsame }
}

my $c = C.new;
# Twice each: the first call installs what the second replays.
for ^2 {
    my @p = 1, 2, 3;
    my $l = (4, 5);
    my $ia = [6, 7];
    is-deeply $c.all, [], 'no arguments';
    is-deeply $c.all(1, 'b', 2.5, True), [1, 'b', 2.5, True], 'scalars';
    is-deeply $c.all(@p), [1, 2, 3], 'an array flattens';
    is-deeply $c.all(@p, 9, @p), [1, 2, 3, 9, 1, 2, 3], 'arrays between scalars';
    is $c.all($l).elems, 1, 'a list in a scalar is one element';
    is $c.all($ia, $ia).elems, 2, 'an array in a scalar is one element';
    is-deeply $c.all((1, (2, (3, 4)))), [1, 2, 3, 4], 'nested lists flatten';
    is $c.all([1, [2, 3]]).elems, 2, 'an array nested in an array stays whole';
    is-deeply $c.all(1..3, 7), [1, 2, 3, 7], 'a range flattens';
    is-deeply $c.all((1, 2, 3).map(* + 1)), [2, 3, 4], 'a Seq flattens';
    is-deeply $c.all(|@p, |(8, 9)), [1, 2, 3, 8, 9], 'slips';
    is $c.all({ a => 1 }).raku, [a => 1].raku, 'a hash flattens into pairs';
    is $c.all(1 .. *).is-lazy, True, 'an infinite range stays lazy';
    is $c.lead('h'), 'h||0', 'a leading parameter alone';
    is $c.lead('h', 1, 2), 'h|1,2|2', 'a leading parameter and the rest';
    is $c.lead(@p, 1), '1 2 3|1|1', 'a leading array is not flattened';
    is $c.named(1, 2), '1,2|7', 'an omitted named parameter';
    is $c.named(1, :k(3), 2), '1,2|3', 'a named argument between positionals';
    is $c.rest(1, :z(3), 2, :b(4)), '1,2|b=4,z=3', 'with a named slurpy';
    is $c.all(1, :zip).elems, 1, 'an unexpected named argument is not an element';
    is $c.ev(@p), '3:Whatever', 'a multi candidate';
    is $c.ev(@p, :signs(1)), '3:1', 'a multi candidate with its named argument';
    is $c.ty(1, 2, 3), 'int 2', 'typed leading parameter, first candidate';
    is $c.ty('a', @p), 'str 3', 'typed leading parameter, second candidate';
    is D.new.defer(1, @p), 'D:4 C:4', 'callsame forwards the arguments';
    is $c.again(1), '1,1,2,3', 'recursion';

    is $c.mutate(@p), 4, 'the body can change the slurpy';
    is-deeply @p, [1, 2, 3], 'and the caller keeps its array';
    my $n = 10;
    is $c.bump($n), 11, 'an element is writable';
    is $n, 10, 'and is not the variable';
    my $e := @p[1];
    is $c.bump($e, 1), 3, 'an element bound elsewhere';
    is-deeply @p, [1, 2, 3], 'is read through its container';
    is-deeply $c.keep(@p), [1, 2, 3], 'an attribute assigned from it is a copy';
    my &f = $c.closure(@p);
    $c.closure(4, 5);
    is f(), '1-2-3', 'a closure keeps its own slurpy';
}

done-testing;
