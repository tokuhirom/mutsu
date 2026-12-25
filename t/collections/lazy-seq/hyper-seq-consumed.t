use Test;

# A HyperSeq or RaceSeq gives its iterator once: a method that iterates it
# consumes it, one that caches it keeps the elements (#24283).

plan 7;

sub fresh() { (1..3).hyper.map(* + 1) }
sub consumed(&code) {
    try code();
    $! ~~ X::Seq::Consumed
}

subtest 'a method that iterates consumes' => {
    my @methods = <list List Array Seq eager flat Slip elems end sum min max sort reverse
        join head tail skip first unique squish pick roll kv pairs keys values
        combinations permutations any all Set Bag Mix Supply iterator>;
    plan @methods.elems;
    for @methods -> $name {
        my $s = fresh();
        $s."$name"();
        ok consumed({ $s.list }), ".$name";
    }
}

subtest 'a consumed sequence cannot be cached either' => {
    my @methods = <cache Str gist Numeric fmt>;
    plan @methods + 1;
    for @methods -> $name {
        my $s = fresh();
        $s.list;
        ok consumed({ $s."$name"() }), ".$name";
    }
    my $s = fresh();
    $s.list;
    ok consumed({ $s[0] }), 'a subscript';
}

subtest 'a method that caches keeps the elements' => {
    my @methods = <cache Str gist Numeric fmt>;
    plan @methods + 2;
    for @methods -> $name {
        my $s = fresh();
        $s."$name"();
        $s.list;
        is-deeply $s.list.List, (2, 3, 4), ".$name";
    }
    my $s = fresh();
    is $s[0] + $s[1], 5, 'two subscripts';
    is-deeply $s.list.List, (2, 3, 4), 'the list after a subscript';
}

subtest 'reads that do neither' => {
    plan 6;
    my $s = fresh();
    ok $s.Bool, '.Bool';
    ok $s.defined, '.defined';
    ok $s.isa(HyperSeq), '.isa';
    is $s.is-lazy, False, '.is-lazy';
    is $s.elems, 3, 'the elements are still there';
    ok $s.Bool, '.Bool of a consumed sequence';
}

subtest 'binding to an array parameter caches' => {
    plan 3;
    sub count(@a) { @a.elems }
    my $s = fresh();
    is count($s) + count($s), 6, 'two calls';
    is $s.elems, 3, 'a method after them';
    my $t = fresh();
    $t.list;
    ok consumed({ count($t) }), 'a consumed sequence is refused';
}

subtest 'race, and the message' => {
    plan 2;
    my $s = (1..3).race.map(* + 1);
    $s.elems;
    try $s.elems;
    isa-ok $!, X::Seq::Consumed, 'a RaceSeq';
    like $!.message, /'RaceSeq'/, 'names its class';
}

subtest 'the gist inside another value' => {
    plan 3;
    is any(1, (2, 3).hyper).gist, 'any(1, (2 3))', 'a junction';
    is any(1, (2, 3).race).gist, 'any(1, (2 3))', 'a junction of a RaceSeq';
    is (a => (2, 3).hyper).gist, 'a => (2 3)', 'a pair';
}
