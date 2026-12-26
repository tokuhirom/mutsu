use Test;

# `.wrap` on the `gist` or `Str` of a built-in type: `say`, `print` and the
# elements of a list go through the wrapper as well (part of #23411).

plan 17;

{
    my $h = Int.^find_method('gist').wrap(method { '<' ~ callsame() ~ '>' });
    is 3.gist, '<3>', 'the method call';
    is [1, [2, 'x']].gist, '[<1> [<2> x]]', 'the elements of an array';
    is {a => 1}.gist, '{a => <1>}', 'the values of a hash';
    is 1.5.gist, '1.5', 'another type keeps its gist';
    $h.restore;
    is [1, 2].gist, '[1 2]', 'a restored gist';
}

{
    my enum E <a b>;
    my enum F <c d>;
    my $m = E.^find_method('gist');
    ok $m === E.^find_method('gist'), 'one method object per enum';
    my $h = $m.wrap(method { 'w' });
    is a.gist, 'w', 'a wrapped gist of an enum';
    is [a, b].gist, '[w w]', 'and in a list';
    is c.gist, 'c', 'another enum is not wrapped';
    is True.gist, 'True', 'nor is Bool';
    $h.restore;
    is a.gist, 'a', 'restored';
}

{
    my enum G <e>;
    G.^find_method('Str').wrap(method { 'w' });
    is e.Str, 'w', 'a wrapped Str of an enum';
}

{
    my class C { }
    my $h = Mu.^find_method('gist').wrap(method { 'w' });
    my @got = 3.gist, 'x'.gist, C.new.gist;
    $h.restore;
    is @got[0], '3', 'a wrapped Mu.gist does not reach Int';
    is @got[1], 'x', 'nor Str';
    is @got[2], 'w', 'but a class without a gist';
}

# `say` and `print` write for themselves, so they run in a program of their own.
{
    my $code = 'enum E <a b>; Int.^find_method("gist").wrap(method { "w" }); E.^find_method("gist").wrap(method { "v" }); say 3; say [4, a]; say a';
    is run($*EXECUTABLE, '-e', $code, :out).out.slurp(:close), "w\n[w v]\nv\n", 'say';
    $code = 'Int.^find_method("Str").wrap(method { "w" }); put 3; print 3';
    is run($*EXECUTABLE, '-e', $code, :out).out.slurp(:close), "w\nw", 'put and print';
}
