use Test;

# A value read as a list, and the methods that map a collection's values
# (https://github.com/tokuhirom/mutsu/issues/24234).

plan 11;

subtest 'a variable keeps the Seq or Slip of one undefined value' => {
    plan 5;
    my $seq = (Any,).Seq;
    is $seq.raku, '$((Any,).Seq)', 'a Seq of Any';
    my $bound := Any.reverse;
    is $bound.raku, '(Any,).Seq', 'bound, not assigned';
    my $slip = slip(Any);
    is $slip.elems, 1, 'a Slip of Any';
    my $nil = slip(Nil);
    isa-ok $nil, Slip, 'a Slip of Nil';
    my $repeated = (Any xx 1);
    isa-ok $repeated, Seq, 'xx 1 of an undefined value';
}

subtest '.raku of an object in a container' => {
    plan 3;
    my $date = Date.new(2024, 2, 29).item;
    is $date.raku, 'Date.new(2024,2,29)', 'an itemized object';
    my $seq = (Date.new(2024, 2, 29),).Seq;
    is $seq.raku, '$((Date.new(2024,2,29),).Seq)', 'a Seq of objects held by a variable';
    is $seq.item.raku, '$((Date.new(2024,2,29),).Seq)', 'and itemized';
}

subtest 'Capture of a date' => {
    plan 5;
    is Date.new(2024, 2, 29).Capture.raku,
        '\(:day(29), :daycount(60369), :formatter(Callable), :month(2), :year(2024))', 'Date';
    is DateTime.new(0).Capture.keys.sort.join(' '),
        'day daycount formatter hour minute month second timezone year', 'DateTime';
    my class Named is Date { has $.name }
    is Named.new(2024, 1, 2, name => 'x').Capture.keys.sort.join(' '),
        'day daycount formatter month name year', 'a subclass';
    is ~Date.today(formatter => { 'today' }), 'today', 'Date.today(:&formatter)';
    is ~Date.new-from-daycount(5, formatter => { 'five' }), 'five', 'Date.new-from-daycount(:&formatter)';
}

subtest 'Capture of an enum value, and a slice of a Capture' => {
    plan 4;
    throws-like { Less.Capture }, X::Cannot::Capture, 'an enum value has no Capture';
    my $c = \(1, :a(2), :b(3));
    is-deeply $c<a b>, (2, 3), 'several named arguments';
    is $c<a z>.raku, '(2, Nil)', 'a missing one is Nil';
    is-deeply $c.collate.List, (1,), 'collate reads the positionals';
}

subtest 'deepmap, duckmap and nodemap keep the type' => {
    plan 14;
    is-deeply set(1, 2).deepmap({ $_ }), set(1, 2), 'Set.deepmap';
    is-deeply set(1, 2).deepmap({ 0 }), set(), 'an element whose weight becomes 0 is dropped';
    is-deeply bag(1, 1).deepmap(* + 1), (1 => 3).Bag, 'Bag.deepmap';
    is-deeply bag(1, 1).nodemap(* + 1), (1 => 3).Bag, 'Bag.nodemap';
    is-deeply (a => 1.5).Mix.deepmap(* + 1), (a => 2).Mix, 'Mix.deepmap stores Ints';
    is-deeply (a => 1.5).Mix.nodemap(* + 1), (a => 2.5).Mix, 'Mix.nodemap does not';
    is-deeply <a a>.BagHash.duckmap(* + 1), (a => 3).BagHash, 'BagHash.duckmap';
    is-deeply <a b>.SetHash.nodemap({ $_ }), <a b>.SetHash, 'SetHash.nodemap';
    is-deeply <a a b>.Bag.deepmap({ next if $_ == 1; $_ }), (a => 2).Bag, 'next';
    is Map.new((a => (1, 2))).deepmap(* + 1).raku, 'Map.new((:a((2, 3))))', 'Map.deepmap';
    is Map.new((a => 1)).nodemap(* + 1).raku, 'Map.new((:a(2)))', 'Map.nodemap';
    throws-like { Map.new((a => 1)).duckmap(* + 1) }, X::Assignment::RO, 'Map.duckmap';
    throws-like { bag(1).duckmap({ $_ }) }, X::Assignment::RO, 'Bag.duckmap';
    my Int %typed = a => 1;
    isa-ok %typed.deepmap(* + 1), Hash[Int], 'a typed hash';
}

subtest 'the list methods of an object that is no list' => {
    plan 9;
    my $signature = :($x);
    is $signature.list.elems, 1, 'Signature.list';
    is $signature.head.raku, ':($x)', 'Signature.head';
    is $signature.kv.elems, 2, 'Signature.kv';
    is $signature.values.elems, 1, 'Signature.values';
    is $signature.params[0].pairs.elems, 1, 'Parameter.pairs';
    is Semaphore.new(1).Array.elems, 1, 'Semaphore.Array';
    is $*KERNEL.tail.^name, 'Kernel', 'Kernel.tail';
    is $*VM.reverse.elems, 1, 'VM.reverse';
    my $star = *;
    is $star.reverse.raku, '(*,).Seq', 'Whatever.reverse';
}

subtest 'methods whose every candidate wants a defined invocant' => {
    plan 5;
    throws-like { Any.minmax }, X::Multi::NoMatch, 'minmax';
    throws-like { Int.minmax }, X::Multi::NoMatch, 'minmax of Int';
    throws-like { Any.batch(2) }, X::Multi::NoMatch, 'batch',
        message => /'batch(Any:U: Int:D)'/;
    throws-like { Any.toggle({ True }) }, X::Multi::NoMatch, 'toggle',
        message => /'toggle(Any:U: Block:D)'/;
    is-deeply Any.produce(&[+]), Nil, 'produce of an undefined invocant is Nil';
}

subtest 'tree and eager' => {
    plan 4;
    is (1.5 .. 4).tree.raku, '$((1.5, 2.5, 3.5).Seq)', 'a Range of Rats';
    is ('a' .. 'c').tree.raku, '$(("a", "b", "c").Seq)', 'a Range of strings';
    is-deeply Blob.new(1, 2).eager, (1, 2), 'Blob.eager';
    is-deeply Buf.new(1, 2).eager, (1, 2), 'Buf.eager';
}

subtest 'a junction, a Whatever and a Map' => {
    plan 3;
    is-deeply any(1, 2).is-lazy, False, 'is-lazy asks the junction itself';
    my $star = *;
    is-deeply $star.ACCEPTS(1), True, 'Whatever.ACCEPTS';
    throws-like { Map.new((a => 1)).default }, X::Method::NotFound, 'Map has no default';
}

subtest 'a Failure operand throws beside a string that is no number' => {
    plan 3;
    my $failure = 'a' + 1;
    throws-like { my $ = $failure + 'c' }, X::Str::Numeric, 'on the left';
    my $right = 'b' + 1;
    ok ('c' * $right) ~~ Failure, 'the string on the left answers first';
    $right.so;
    throws-like { <a b c>.produce({ $^a + $^b }).elems }, X::Str::Numeric, 'produce';
}

subtest 'plain values are unchanged' => {
    plan 3;
    my $x = [Any];
    is $x.elems, 1, 'an Array of Any';
    is (1, set(1)).deepmap({ $_ }).raku, '(1, Set.new(1))', 'a Set in a list is one leaf';
    is-deeply Hash.new.default, Any, 'Hash.default';
}
