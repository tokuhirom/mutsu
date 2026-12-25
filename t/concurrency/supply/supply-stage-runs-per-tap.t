use Test;

# The callbacks of a stage over a finite or on-demand supply run when the stage is
# tapped, once per tap, and not when the stage is made (#24166).

plan 29;

my @ran;
sub ran($v) { @ran.push('x'); $v }

sub check($name, $stage, @want, :$runs!) {
    is @ran.elems, 0, "$name: nothing runs before a tap";
    my (@one, @two);
    $stage.tap({ @one.push: $_ });
    my $first = @ran.elems;
    $stage.tap({ @two.push: $_ });
    is-deeply (@one.List, @two.List, $first, @ran.elems), (@want.List, @want.List, $runs, 2 * $runs),
        "$name: each tap runs it";
    @ran = ();
}

my $s = Supply.from-list(3, 1, 2);
check 'map', $s.map({ ran($_ * 2) }), (6, 2, 4), :3runs;
check 'grep', $s.grep({ ran($_ > 1) }), (3, 2), :3runs;
check 'reduce', $s.reduce({ ran($^a + $^b) }), (6,), :2runs;
check 'produce', $s.produce({ ran($^a + $^b) }), (3, 4, 6), :2runs;
check 'unique', $s.unique(:as({ ran($_ % 2) })), (3, 2), :3runs;
check 'sort', $s.sort({ ran($_) }), (1, 2, 3), :3runs;
check 'classify', $s.classify({ ran($_ %% 2) }).map(*.key), (False, True), :3runs;
check 'a chain', $s.map({ ran($_) }).sort.map(* + 1), (2, 3, 4), :3runs;
check 'a supply block', (supply { ran(1); emit 5; emit 4 }).sort, (4, 5), :1runs;
check 'first on a supply block', (supply { ran(1); emit 5; emit 4 }).first(* < 5), (4,), :1runs;

{
    my @got;
    $s.map({ @got.push("m$_"); $_ }).tap({ @got.push("t$_") });
    is @got.join(' '), 'm3 t3 m1 t1 m2 t2', 'a mapped value is delivered before the next is mapped';
}

{
    my @got;
    $s.first({ $_ < 3 }).tap({ @got.push: $_ }, done => { @got.push: 'done' });
    is @got.join(' '), '1 done', 'first';
    @got = ();
    $s.first({ $_ < 3 }, :end).tap({ @got.push: $_ }, done => { @got.push: 'done' });
    is @got.join(' '), '2 done', 'first with :end';
    @got = ();
    $s.first({ $_ > 9 }).tap({ @got.push: $_ }, done => { @got.push: 'done' });
    is @got.join(' '), 'done', 'first without a match';
}

{
    my @got;
    $s.map({ die 'no' if $_ == 1; $_ }).tap({ @got.push: $_ }, quit => { @got.push: 'quit' });
    is @got.head(2).join(' '), '3 quit', 'a mapper that dies quits the supply';
}

{
    my @got;
    react { whenever $s.map(* + 1).sort { @got.push: $_; LAST @got.push: 'last' } }
    is @got.join(' '), '2 3 4 last', 'in a react block';
}

is (await $s.map(* + 1)), 3, 'await gives the last value';
is-deeply $s.map(* + 1).list.List, (4, 2, 3), '.list';

sub made() { my $*A = 7; $s.map({ $*A // 'none' }) }
{
    my @got;
    made().tap({ @got.push: $_ });
    is @got.join(' '), 'none none none', 'a mapper does not see the dynamic variables of its maker';
}
