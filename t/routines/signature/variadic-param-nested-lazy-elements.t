use Test;

# A `*@` slurpy flattens a list argument that holds a `.map`/`.grep`/`gather`
# nobody has read yet, and stays lazy over an array with a lazy tail (#23268).

sub r(*@r) { @r.raku }

is r((1, (2, 3).map(* + 1))), '[1, 3, 4]', 'a .map inside a list argument';
is r(((2, 3).map(* + 1),)), '[3, 4]', 'a .map as the only element';
is r((1, ((2, 3).map(* + 1), 4))), '[1, 3, 4, 4]', 'a .map two lists down';
is r((1, (2, 3).grep(* > 2))), '[1, 3]', 'a .grep inside a list argument';
is r((1, (gather { take 1; take 2 }))), '[1, 1, 2]', 'a gather inside a list argument';
is r((1, (2, 3).map(* + 1)), 5), '[1, 3, 4, 5]', 'followed by another argument';
is r((2, 3).map({ (1, 2).map(* + $_) })), '[3, 4, 4, 5]', 'a .map whose callback answers a .map';
is r([1, (2, 3).map(* + 1)]), '[1, (3, 4).Seq]', 'an Array argument keeps its elements whole';
is r((1, $((2, 3).map(* + 1)))), '[1, (3, 4).Seq]', 'an itemized Seq is one element';

{
    my $calls = 0;
    sub n(*@r) { @r.elems }
    is n((1, (2, 3).map({ $calls++; $_ }))), 3, 'the elements are counted';
    is $calls, 2, 'the callback ran once for each';
    my \s = (2, 3).map(* + 1);
    is n((1, s)), 3, 'a named Seq inside a list argument';
    dies-ok { s.elems }, 'and binding was its one read';
}

{
    class M { method m(*@r) { @r.raku } }
    is M.m((1, (2, 3).map(* + 1))), '[1, 3, 4]', 'a method slurpy';
    my &f = -> *@r { @r.raku };
    is f((1, (2, 3).map(* + 1))), '[1, 3, 4]', 'a pointy block slurpy';
    sub u { @_.raku }
    is u((1, (2, 3).map(* + 1))), '[1, 3, 4]', 'the implicit @_';
    sub s(*[$a, $b, $c]) { "$a $b $c" }
    is s((1, (2, 3).map(* + 1))), '1 3 4', 'a slurpy with a sub-signature';
    sub w(*@r where { $_[0] == 1 }) { @r.raku }
    is w((1, (2, 3).map(* + 1))), '[1, 3, 4]', 'a slurpy with a where clause';
    multi d(*@r where { .elems == 3 }) { @r.raku }
    multi d(*@r) { 'no' }
    is d((1, (2, 3).map(* + 1))), '[1, 3, 4]', 'multi dispatch counts the nested elements';
}

{
    my @z = lazy 1..*;
    sub l(*@r) { @r.is-lazy, @r[^3] }
    is-deeply l(@z), (True, (1, 2, 3)), 'an array with a lazy tail';
    is-deeply l(0, @z), (True, (0, 1, 2)), 'after a plain argument';
    is-deeply l(@z, 5), (True, (1, 2, 3)), 'before a plain argument';
    my @f = lazy 1..5;
    is-deeply l(@f), (True, (1, 2, 3)), 'a finite lazy array stays lazy';
    sub g(*@r) { @r.gist }
    is g(0, @z), '[...]', 'its gist';
    sub e(*@r) { @r.elems }
    throws-like { sink e(@z).Int }, X::Cannot::Lazy, 'it has no .elems';
    my $held = @z;
    is e($held), 1, 'a $ variable holding it is one element';
    sub a(*@r) { @r[0] = 9; @r[^2] }
    is-deeply a(@z), (9, 2), 'its elements can be assigned';
    is @z[0], 1, 'without reaching the source';
    sub i(*@r) { my $n = 0; for @r { last if ++$n > 3 }; $n }
    is i(@z), 4, 'a loop over it stops when told';
}

{
    my @z = lazy 1..*;
    sub o(+@r) { @r.^name, @r.is-lazy, @r[^3] }
    is-deeply o(@z), ('Array', True, (1, 2, 3)), '+@r over a lazy array';
    is-deeply o(1..*), ('Array', True, (1, 2, 3)), '+@r over an unbounded Range';
    sub p(+r) { r.^name, r.is-lazy, r[^3] }
    is-deeply p(@z), ('List', True, (1, 2, 3)), '+r over a lazy array';
    sub q(*@r is raw) { @r.is-lazy, @r[^3] }
    is-deeply q(@z), (True, (1, 2, 3)), '*@r is raw over a lazy array';
    is-deeply q(0, @z), (True, (0, 1, 2)), '*@r is raw after a plain argument';
    multi m(*@r where { $_[1] == 2 }) { 'yes' }
    multi m(*@r) { 'no' }
    is m(@z), 'yes', 'a where clause reads its elements';
}

is set((1, (2, 3).map(* + 1))).elems, 3, 'set';
is bag((1, (2, 2).map(* + 1)))<3>, 0, 'bag keys keep their type';
is bag((1, (2, 2).map(* + 1))){3}, 2, 'bag';
is sprintf('%d-%d-%d', (1, (2, 3).map(* + 1))), '1-3-4', 'sprintf';

{
    # The producer writes a variable of the calling scope while the call binds.
    sub r(*@r) { @r.elems }
    sub o(+@r) { @r.elems }
    sub c(@r is copy) { @r.elems }
    sub u([$a, *@b]) { $a }
    my $n = 0;
    r((2, 3).map({ $n++; $_ }));
    is $n, 2, 'a .map argument of *@r counts in the caller';
    r((1, (2, 3).map({ $n++; $_ })));
    is $n, 4, 'so does one inside a list';
    o((2, 3).map({ $n++; $_ }));
    is $n, 6, '+@r';
    c((2, 3).map({ $n++; $_ }));
    is $n, 8, '@r is copy';
    u((2, 3).map({ $n++; $_ }));
    is $n, 10, 'a sub-signature';
}

{
    my @z = lazy 1..*;
    sub l(*@r) { @r.is-lazy, @r[1] }
    sub s(\z) { l(z) }
    is-deeply s(@z), (True, 2), 'a sigilless name for a lazy array';
}

done-testing;
