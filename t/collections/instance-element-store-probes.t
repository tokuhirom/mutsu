use Test;
use NativeCall;
use nqp;

# An element store on an instance asks, per store: does the class (or a
# role it does or puns) declare ASSIGN-POS / ASSIGN-KEY, does it inherit a
# builtin container's backing, and is it an opaque IterationBuffer
# subclass. These answers are now probed by symbol and memoized; each must
# still follow the class actually stored into.

plan 12;

{
    my $a = CArray[Str].new;
    $a[$_] = "w$_" for ^5;
    is $a.elems, 5, 'CArray[Str] stores in a loop extend the array';
    is $a[3], 'w3', 'and each element reads back';
    $a[1] = 'x' for ^3;
    is $a[1], 'x', 'a repeated store to one element keeps the last value';
}

{
    class Rec {
        has @.log;
        method ASSIGN-POS($i, $v) { @!log.push("$i=$v"); $v }
    }
    my $r = Rec.new;
    $r[$_] = $_ * 2 for ^3;
    is $r.log.join(','), '0=0,1=2,2=4', 'a class ASSIGN-POS takes every store';
}

{
    role R { has %.seen; method ASSIGN-KEY($k, $v) { %!seen{$k} = $v; $v } }
    my $p = R.new;
    $p<a> = 1 for ^2;
    $p<b> = 2;
    is $p.seen.keys.sort.join(','), 'a,b', 'a punned role ASSIGN-KEY takes every store';
}

{
    class Arr is Array { }
    my $x = Arr.new;
    $x[$_] = $_ for ^4;
    is $x.elems, 4, 'an Array subclass stores through its backing';
    is $x[2], 2, 'and reads the element back';
}

{
    # Two classes alternating through the same store site: the per-class
    # answers must not leak from one to the other.
    class Plain { has @.got; method ASSIGN-POS($i, $v) { @!got.push($v) } }
    my @objs = Plain.new, CArray[Str].new;
    for ^2 -> $round {
        for @objs -> $o { $o[0] = "r$round" }
    }
    is @objs[0].got.join(','), 'r0,r1', 'the user class saw both stores';
    is @objs[1][0], 'r1', 'the CArray kept the last store';
}

{
    my class OpaqueBuf is IterationBuffer { }
    my $o := OpaqueBuf.new;
    dies-ok { nqp::bindpos($o, 0, 1) },
        'an opaque IterationBuffer subclass still refuses a positional op';
    my $buf := IterationBuffer.new;
    nqp::bindpos($buf, 0, 'ok') for ^2;
    is nqp::atpos($buf, 0), 'ok', 'an IterationBuffer itself still binds';
}

{
    my %h;
    my \alias = %h;
    alias<k> = 1 for ^2;
    is %h<k>, 1, 'a store through a sigilless alias reaches the hash';
}
