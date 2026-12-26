use Test;

# `.grep` with `:k`, `:kv` or `:p` runs its matcher when the answer is read.

plan 16;

{
    my @a = 1, 2, 3;
    my ($k, $kv, $p) = @a.grep(* > 1, :k), @a.grep(* > 1, :kv), @a.grep(* > 1, :p);
    my $listop = grep(* > 1, @a, :k);
    @a[0] = 9;
    is-deeply $k.List, (0, 1, 2), ':k sees a later write';
    is-deeply $kv.List, (0, 9, 1, 2, 2, 3), ':kv sees a later write';
    is-deeply $p.map({ .key, .value }).List, ((0, 9), (1, 2), (2, 3)), ':p sees a later write';
    is-deeply $listop.List, (0, 1, 2), 'so does the listop form';
}

{
    my @log;
    my $found = <a b>.grep({ @log.push: $_; True }, :k);
    is-deeply @log, [], 'nothing has run at the call';
    is-deeply $found.List, (0, 1), 'the indices';
    is-deeply @log, ['a', 'b'], 'the matcher ran once per element';
}

{
    my @log;
    my $found = (1, 2, 3).map({ @log.push: $_; $_ * 10 }).grep(* > 10, :k);
    is-deeply @log, [], 'a .map before it has not run either';
    is-deeply $found.List, (1, 2), 'the indices of the mapped values';
    is-deeply @log, [1, 2, 3], 'the .map ran once';
}

{
    my @a = 5, 6, 7;
    for @a.grep(* > 5, :p) { .value++ }
    is-deeply @a, [5, 7, 8], 'the values of :p are the containers of the array';
}

is @(3 .. 6).grep(* %% 2, :k).elems, 2, '.elems of the indices of a range';
is (3 .. 6).grep(* %% 2, :k).head, 1, '.head of them';
isa-ok (3 .. 6).grep(* %% 2, :k), Seq, 'the answer is a Seq';
is-deeply (3 .. 6).grep(* > 9, :k).Bool, False, 'a Seq of no indices is false';
dies-ok { [1, 2].grep(True, :k) }, 'a Bool matcher is refused at the call';
