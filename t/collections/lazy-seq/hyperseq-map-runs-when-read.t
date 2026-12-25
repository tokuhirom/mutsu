use v6;
use Test;

# `.map` and `.grep` of a hyper or race sequence run their block when the
# result is read, as those of a `Seq` do, and every reader of the result sees
# its elements.

plan 65;

sub h { (1, 2).hyper.map(* + 1) }
sub r { (1, 2, 3).race.grep(* > 1) }

for <hyper race> -> $kind {
    my @log;
    my $seq = (1, 2)."$kind"().map({ @log.push('ran'); $_ + 1 });
    is @log.elems, 0, "$kind.map: the block has not run";
    is-deeply $seq.List, (2, 3), "$kind.map: its elements";
    is @log.elems, 2, "$kind.map: the block ran once an element";

    @log = ();
    $seq = (1, 2)."$kind"().grep({ @log.push('ran'); $_ > 1 });
    is @log.elems, 0, "$kind.grep: the block has not run";
    is-deeply $seq.List, (2,), "$kind.grep: its elements";
    is @log.elems, 2, "$kind.grep: the block ran once an element";

    # A dynamic variable of the caller that reads the result.
    my $*A = 1;
    my sub mk { my $*A = 7; (1, 2)."$kind"().map({ $*A }) }
    is-deeply mk().List, (1, 1), "$kind.map: the reader's dynamic variables";
    my sub inside { my $*A = 7; (1, 2)."$kind"().map({ $*A }).List }
    is-deeply inside(), (7, 7), "$kind.map: read where it was made";

    my $dies = (1, 2)."$kind"().map({ die 'no' });
    dies-ok { $dies.List.elems }, "$kind.map: it dies when it is read";

    @log = ();
    (1, 2)."$kind"().map({ @log.push($_) });
    is @log.elems, 2, "$kind.map: a statement runs it";
}

is h().raku.contains('HyperSeq'), True, '.raku';
is h().gist, '(2 3)', '.gist';
is h().Str, '2 3', '.Str';
is ~h(), '2 3', 'prefix ~';
is "{h()}", '2 3', 'interpolated';
is h().elems, 2, '.elems';
is +h(), 2, 'prefix +';
is -h(), -2, 'prefix -';
is +^h(), -3, 'prefix +^';
is-deeply ^h(), ^2, 'prefix ^';
is h() + 1, 3, 'infix +';
is h() +| 1, 3, 'infix +|';
is h() gcd 4, 2, 'infix gcd';
is ([+] 1, h()), 3, 'a reduction';
is (0, h()).sum, 2, '.sum of a list with one';
is (h(), 1).join(','), '2 3,1', '.join of a list with one';
is (h(), 1).Str, '2 3 1', '.Str of a list with one';
is (join ',', h(), 5), '2,3,5', 'join';
is-deeply (h() (|) (2, 5)), set(2, 3, 5), '(|)';
is-deeply ((2, 5) (&) h()), set(2), '(&)';
ok (h() (==) (2, 3)), '(==)';
ok 3 ∈ h(), '∈';
nok 1 ~~ h(), 'a number does not match one';
is-deeply (h() Z (4, 5)).List, ((2, 4), (3, 5)), 'Z';
is-deeply (h() X~ 1).List, ('21', '31'), 'X~';
is-deeply h() »+» 1, (3, 4), '»+»';
is-deeply h()».abs, (2, 3), '».abs';

{
    my @a = h();
    is-deeply @a, [2, 3], 'assigned to an array';
    @a = |h(), 9;
    is-deeply @a, [2, 3, 9], 'slipped into an array';
    @a = 1;
    @a.append(h());
    is-deeply @a, [1, 2, 3], '.append';
    my @seen;
    @seen.push($_) for h();
    is-deeply @seen, [2, 3], 'for';
}
{
    my sub as-list(List() $x) { $x }
    my sub as-array(Array() $x) { $x }
    my sub slurpy(*@x) { @x }
    my sub two($a, $b) { "$a $b" }
    is-deeply as-list(h()), (2, 3), 'List() $x';
    is-deeply as-array(h()), [2, 3], 'Array() $x';
    is-deeply slurpy(h()), [2, 3], '*@x';
    is two(|h()), '2 3', '|h() to two parameters';
    is-deeply as-list((1, 2).map(* + 1)), (2, 3), 'List() $x of a Seq';
}

# They have the truth of `Mu`, however many elements they hold.
ok ().hyper, 'an empty hyper sequence is true';
ok ().race.Bool, '.Bool';
is ().race.so, True, '.so';
is ().hyper.not, False, '.not';

is-deeply r().sort.List, (2, 3), 'grep of a race';
is h().map(* + 1).grep(* > 3).List, (4,), 'map and grep of the result';

# The value of a program's last statement is sunk, also behind an `if`.
is-deeply run($*EXECUTABLE, '-e', '(1, 2).map({ .say }) if 1', :out).out.slurp(:close).lines,
    ('1', '2'), 'a last statement with `if`';
is-deeply run($*EXECUTABLE, '-e', 'if 1 { (1, 2).hyper.map({ .say }) } else { 3 }', :out, :!err)
    .out.slurp(:close).lines.sort.List, ('1', '2'), 'the block of a last `if`';
is-deeply run($*EXECUTABLE, '-e', 'given 1 { (1, 2).map({ .say }) }', :out).out.slurp(:close).lines,
    ('1', '2'), 'the block of a last `given`';
