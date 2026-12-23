use Test;

# #23198: three hot-path reads answer from a memo or a flag instead of a lock.
# Each block warms the cheap answer up and then changes what it stands for.

plan 14;

class Box { has @.items }

# --- The user-subscript gates remember the function table's version -----------

{
    my @a = 1, 2, 3;
    my $sum = 0;
    $sum += @a[1] for ^200;
    is $sum, 400, 'plain subscripts before any user candidate';

    my $box = Box.new(items => <a b c>);
    {
        multi sub postcircumfix:<[ ]>(Box:D $b, Int:D $i) { "box:" ~ $b.items[$i] }
        is $box[1], 'box:b', 'a candidate declared after the gate was warm is seen';
        is @a[2], 3, 'a plain list still answers from CORE beside it';
    }
    is @a[0], 1, 'and after its scope ended';
}

{
    my @a = 10, 20;
    my $warm = 0;
    $warm += @a[0] for ^50;
    is $warm, 500, 'warm again';
    my $got = EVAL q[
        multi sub postcircumfix:<[ ]>(Box:D $b, Int:D $i) { "eval:" ~ $b.items[$i] }
        Box.new(items => <x y z>)[2]
    ];
    is $got, 'eval:z', 'a candidate an EVAL declares is seen inside it';
    is @a[1], 20, 'and the list read after the EVAL is unaffected';
}

# --- The EVAL-unit flag: an operator declared outside is in scope inside ------

{
    class Money { has $.n }
    multi sub infix:<+>(Money:D $a, Money:D $b) { Money.new(n => $a.n + $b.n) }
    my $before = 0;
    $before = $before + $_ for ^100;
    is $before, 4950, 'core + with a user candidate declared';
    is (Money.new(n => 1) + Money.new(n => 2)).n, 3, 'the user candidate runs';
    is EVAL('(Money.new(n => 3) + Money.new(n => 4)).n'), 7,
        'it is in scope inside an EVAL';
    is EVAL(q[EVAL('(Money.new(n => 5) + Money.new(n => 6)).n')]), 11,
        'and inside an EVAL nested in an EVAL';
}

# --- Thread clones still know they are one -------------------------------------

{
    my @shared = 1, 2, 3;
    my %h = a => 1;
    my @r = await (^4).map: -> $i {
        start {
            my @own = @shared.map(* + $i);
            my $s = 0;
            $s += @own[$_ % 3] for ^30;
            $s + %h<a>
        }
    };
    is-deeply @r.sort.List, (61, 91, 121, 151), 'aggregates read in thread clones';

    my @seen;
    my $lock = Lock.new;
    await (^4).map: -> $i { start { $lock.protect: { @seen.push($i) } } };
    is-deeply @seen.sort.List, (0, 1, 2, 3), 'pushes from thread clones reach the main thread';

    my $said = '';
    await start { $said = 'from a clone' };
    is $said, 'from a clone', 'a store from a clone is seen';
}
