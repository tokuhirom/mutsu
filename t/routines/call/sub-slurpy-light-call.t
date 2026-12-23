use Test;

# A sub whose signature ends in a plain `*@r`, `*%o` or both is called on the
# light frame: the surplus arguments are packed into the slurpy first. Each
# check runs repeatedly, so that the call site's cached path answers too.

plan 16;

sub r(*@r)            { "{@r.elems}|{@r.raku}" }
sub ar($a, *@r)       { "$a/{@r.raku}" }
sub ah($a, *%o)       { "$a/{%o.raku}" }
sub arh($a, *@r, *%o) { "$a/{@r.raku}/{%o.raku}" }

sub each-time(&code, $expected, $desc) {
    my @got = (^4).map({ code() });
    is-deeply @got.unique.List, ($expected,), $desc;
}

my @a = 1, 2, 3;
my $l = (4, 5);
my $s = [6, 7];
my %h = k => 1;

each-time { (r(), r(1), r(1, 'a', 2.5, True), r(Nil), r(Int, Any)).join(' ') },
    '0|[] 1|[1] 4|[1, "a", 2.5, Bool::True] 1|[Nil] 2|[Int, Any]',
    'scalars';

each-time { (r(@a), r(@a, 4), r((1, (2, 3)), 4), r([1, [2, 3]]), r([]), r(())).join(' ') },
    '3|[1, 2, 3] 4|[1, 2, 3, 4] 4|[1, 2, 3, 4] 2|[1, [2, 3]] 0|[] 0|[]',
    'lists and arrays flatten as deep as Rakudo does';

each-time { (r($l), r($s, @a), r((1, $(2, 3))), r((1, [2, 3]))).join(' ') },
    '1|[(4, 5),] 4|[[6, 7], 1, 2, 3] 2|[1, (2, 3)] 3|[1, 2, 3]',
    'an itemized list stays one element';

each-time { (r(1..3), r((1, 2..3)), r(%h), r((1, 2).Seq), r(@a.map(* + 1)), r((1, (2, 3).Seq))).join(' ') },
    '3|[1, 2, 3] 3|[1, 2, 3] 1|[:k(1)] 2|[1, 2] 3|[2, 3, 4] 3|[1, 2, 3]',
    'ranges, hashes and Seqs, also inside a list';

each-time { (ar(1), ar(1, 2, 3), ar(9, @a)).join(' ') },
    '1/[] 1/[2, 3] 9/[1, 2, 3]', 'a positional before the slurpy';

each-time { (ah(1), ah(1, :x(2)), arh(1), arh(1, 2), arh(1, 2, :z), arh(:z, 1)).join(' ') },
    '1/{} 1/{:x(2)} 1/[]/{} 1/[2]/{} 1/[2]/{:z} 1/[]/{:z}',
    'a named slurpy, empty and filled';

{
    my @errors = (^3).map({
        |((try ar(|())) // $!.^name, (try ah(1, |(2,))) // $!.^name,
          (try ah(|())) // $!.^name, (try arh(:z, |())) // $!.^name)
    });
    is @errors.elems, 12, 'a call with a wrong argument count dies';
    ok so(@errors.all eq 'X::AdHoc' | 'X::TypeCheck::Argument'), 'with a binding error';
}

{
    sub mut(*@r) { @r.push(9); @r.shift; @r.elems }
    sub inc(*@r) { @r[0]++; @r[0] }
    my $v = 1;
    my @seen = (^3).map({ |(mut(@a), inc($v), inc(@a)) });
    is @seen.join(' '), '3 2 2 3 2 2 3 2 2',
        'the body changes its own array';
    is-deeply ($v, @a.List), (1, (1, 2, 3)), 'and not the arguments';
}

{
    sub clo(*@r) { -> { @r.join(',') } }
    my @c = (1..3).map({ clo($_, $_ * 2) });
    is @c.map({ $_() }).join(' '), '1,2 2,4 3,6', 'closures keep the array of their own call';
}

{
    sub rec($n, *@r) { $n ?? rec($n - 1, @r, $n) !! @r.join(' ') }
    is (rec(4), rec(2, 9)).join('/'), '4 3 2 1/9 2 1', 'recursion';
}

{
    multi m($a)          { 'one' }
    multi m($a, *@r)     { "more {@r}" }
    multi m(Str $a, *@r) { "str {@r}" }
    each-time { (m(1), m(1, 2), m('a', 3, [4, 5]), m(1, 2..4)).join('/') },
        'one/more 2/str 3 4 5/more 2 3 4', 'multi candidates';
}

{
    my $fetched = 0;
    sub prx() is rw { Proxy.new(FETCH => { $fetched++; 5 }, STORE => -> $, $ { }) }
    my &f = &r;
    each-time { (f(1, 2), f(prx()), f(1, prx())).join(' ') },
        '2|[1, 2] 1|[5] 2|[1, 5]', 'a call through a variable, and a Proxy argument';
}

{
    # An element is bare, so immutable, when the call passes only bare values.
    sub wr(*@r) { (try { @r[0] = 5; 'written' }) // 'immutable' }
    sub total(*@r) { my $s = 0; for @r { $s += $_ }; $s }
    my $v = 1;
    my &w = &wr;
    each-time { (wr(1), wr($v), wr(1, $v), w(1), w($v), total(1, 2), total(@a), $v).join(' ') },
        'immutable written written immutable written 3 6 1', 'elements of a bare call';
}

{
    class Walks does Iterable { method iterator { (7, 8).iterator } }
    class Takes { method m(*@r) { @r.raku } }
    my $o = Takes.new;
    each-time { (r(Walks.new), $o.m(Walks.new), $o.m(1, Walks.new)).join(' ') },
        '2|[7, 8] [7, 8] [1, 7, 8]', 'an object that iterates, to a sub and to a method';
}
