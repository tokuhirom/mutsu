use Test;

# Operators that take a whole list, objects of the program where a list is read,
# and slices of native arrays.
# Each expected text is what Rakudo prints.

plan 16;

{
    my sub infix:<foo>(*@a) is assoc<list> { "(" ~ @a.join(" f ") ~ ")" };
    is (|([\foo] 1, 2, 3)).join(' '), '(1) (1 f 2) (1 f 2 f 3)', 'each prefix of a list operator is one call';
}

{
    my sub infix:<foo>(*@a) is assoc<list> { "(" ~ @a.join(" f ") ~ ")" };
    is ((1..3).reduce(&infix:<foo>), |(1, 2, 3).produce(&infix:<foo>)).join(' '), '(1 f 2 f 3) (1) (1 f 2) (1 f 2 f 3)', 'reduce and produce of a list operator';
}

{
    my sub infix:<foo>($a, $b) is assoc<right> { "($a f $b)" };
    is ((1 Rfoo 2 Rfoo 3), (1 foo 2 foo 3)).join(' '), '(3 f (2 f 1)) (1 f (2 f 3))', 'R turns a right-associative operator around';
}

{
    my class I does Iterable { method iterator { (3, 1, 2).iterator } };
    my $i = I.new; my sub f(*@a) { @a.elems };
    is (f(|$i), f($i), f(I.new), join(",", |$i), (1, |$i, 2).elems).join(' '), '3 1 3 3,1,2 3', 'a slurpy takes the elements of a slipped object';
}

{
    my class I does Iterable { method iterator { (3, 1, 2).iterator } };
    my $i = I.new;
    is (sort($i).elems, reverse($i).elems, sort(I.new).elems).join(' '), '1 1 1', 'an Iterable object is one value to sort and reverse';
}

{
    my class I does Iterable { method iterator { (3, 1, 2).iterator };
    method list { (3, 1, 2) } };
    my $i = I.new;
    is (sort($i).elems, reverse($i).elems, |sort(I.new), |reverse(I.new)).join(' '), '1 1 1 2 3 2 1 3', 'unless it has a list and is in no container';
}

{
    my class P does Iterable does Positional { method iterator { (3, 1, 2).iterator } };
    my $p = P.new;
    is (|sort($p), |sort(-*, $p), reverse($p).elems).join(' '), '1 2 3 3 2 1 1', 'a Positional object is sorted, with a key too';
}

{
    my class A is Array { };
    my $a = A.new(3, 1, 2);
    is (|sort($a), |reverse($a), |sort(-*, $a)).join(' '), '1 2 3 2 1 3 3 2 1', 'an Array of a class of its own';
}

{
    my class I does Iterable { method iterator { (3, 1, 2).iterator } };
    my $i = I.new;
    is ($i.classify(* %% 2){False}.join(","), $i.classify(* %% 2){True}.join(",")).join(' '), '3,1 2', 'an Iterable object is classified by its elements';
}

{
    my class R does Real { method Bridge { 2.5e0 } };
    my $r = R.new;
    is (([+] $r).^name, ([*] $r).^name, ([-] $r).^name, ([gcd] $r).^name, ($r,).reduce(&[+]).^name, ([+] $r, 1).^name).join(' '), 'R R R Int R Num', 'one Real object is its own sum';
}

{
    my int @a = 1, 2, 3;
    my $list = (0, 1);
    my @i = 0, 1;
    constant POSITIONS = (0, 1);
    sub positions { (0, 1) }
    my @names = @a[(0, 1)].^name, @a[(0,)].^name, @a[|(0, 1)].^name, @a[0 xx 2].^name,
        @a[@$list].^name, @a[(0, 1).List].^name, @a[positions].^name, @a[POSITIONS].^name,
        @a[@i].^name, @a[0 .. 1].^name;
    is @names.unique.join(' '), 'array[int]',
        'a list of positions selects a native array from one';
    my num @n = 1e0, 2e0;
    is @n[(0, 1)].^name, 'array[num]', 'also from an array of num';
}

{
    my int @a = 1, 2, 3; $_++ for @a[0, 1];
    is (|@a).join(' '), '2 3 3', 'and are still its elements';
}

{
    my class H is Hash { };
    is (H.new.lazy.^name).join(' '), 'Seq', 'a Hash of a class of its own is lazy on request';
}

{
    my class I { };
    my $i = I.new;
    is ($i<a b>[0].exception.message).join(' '), 'Type I does not support associative indexing.', 'a failure of several keys names the class as written';
}

{
    my int @a = 1, 2;
    throws-like { @a.default }, X::Method::NotFound, 'a native array has no default';
}
