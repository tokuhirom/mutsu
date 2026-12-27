use Test;

# https://github.com/tokuhirom/mutsu/issues/24841
plan 12;

sub taken() { gather { take $_ * 2 for 1..4 } }

subtest 'a positional :exists of a Range or a lazy list' => {
    plan 6;
    ok (1..6)[0]:exists, 'a Range has its first element';
    nok (1..6)[9]:exists, 'and none past its end';
    ok (1, 1, *+* ... *)[3]:exists, 'an endless sequence';
    ok (1..*).kv[0]:exists, 'a stage over an endless Range';
    ok (1..*).unique[2]:exists, 'an adaptor stage';
    is-deeply (1..6)[0, 9]:exists, (True, False), 'a slice';
}

subtest 'grep with an adverb on a list that is read lazily' => {
    plan 5;
    is-deeply taken().grep(* > 4, :k).List, (2, 3), ':k';
    is-deeply taken().grep(* > 4, :kv).List, (2, 6, 3, 8), ':kv';
    is-deeply taken().grep(* > 6, :p).List, (3 => 8,), ':p';
    is-deeply (1..*).grep(* %% 3, :k).head(2).List, (2, 5), 'an endless Range';
    is-deeply (1, 1, *+* ... *).grep(*.is-prime, :k)[^3], (2, 3, 4), 'an endless sequence';
}

subtest 'methods that read a gather through a stage' => {
    plan 8;
    is-deeply taken().map(* + 1).rotate(1).List, (5, 7, 9, 3), 'rotate';
    is-deeply taken().map(* + 1).pairup.List, (3 => 5, 7 => 9), 'pairup';
    is-deeply taken().map(* + 1).slice(1, 2).List, (5, 7), 'slice';
    is-deeply taken().map(* + 1).collate.List, (3, 5, 7, 9), 'collate';
    is-deeply taken().map(* + 1).minpairs.List, (0 => 3,), 'minpairs';
    is-deeply taken().map(* + 1).maxpairs.List, (3 => 9,), 'maxpairs';
    is taken().map(* + 1).fmt('%02d'), '03 05 07 09', 'fmt';
    is-deeply taken().map(* + 1).Capture, \(3, 5, 7, 9), 'Capture';
}

subtest 'the same on a list marked lazy' => {
    plan 9;
    is-deeply (1..4).lazy.map(* + 1).pairup.List, (2 => 3, 4 => 5), 'pairup';
    is-deeply (1..4).lazy.minpairs.List, (0 => 1,), 'minpairs';
    is-deeply (1..4).lazy.maxpairs.List, (3 => 4,), 'maxpairs';
    is-deeply (1..*).map(* + 1).slice(1, 3).List, (3, 5), 'slice';
    is-deeply (1..*).pairup.head(2).List, (1 => 2, 3 => 4), 'pairup of an endless Range';
    is-deeply (1..*).map(* + 1).pairup[^2], (2 => 3, 4 => 5), 'pairup of an endless stage';
    throws-like { (1..4).lazy.collate }, X::Cannot::Lazy, 'collate refuses it';
    is-deeply (1..4).lazy[1..*], (2, 3, 4), 'the rest of a list that ends is a List';
    is (1..4).lazy.List.Seq.^name, 'Seq', '.List.Seq is a Seq';
}

subtest 'a stage over a lazy list is lazy' => {
    plan 10;
    ok (1..4).lazy."$_"().is-lazy, ".$_" for <kv pairs antipairs keys squish unique repeated>;
    ok (1..4).lazy.rotor(2).is-lazy, '.rotor';
    ok (1..4).lazy.batch(2).is-lazy, '.batch';
    ok (1..4).lazy.produce(&[+]).is-lazy, '.produce';
}

subtest 'a Slip is subscripted and hypered as a list' => {
    plan 6;
    is-deeply (slip(1, 2, 3)[1]:p), (1 => 2), ':p';
    is-deeply (slip(1, 2, 3)[1]:kv), (1, 2), ':kv';
    isa-ok slip(1, 2)>>.Str, Slip, 'a hyper method call gives a Slip';
    is-deeply slip(1, 2)>>.Str.List, ('1', '2'), 'of each result';
    is-deeply slip((1, 2), 3).nodemap(*.elems).List, (2, 1), 'nodemap';
    is-deeply slip(1, 2).values, (1, 2).Seq, 'values is a Seq';
}

subtest '.Map reads a list as Map.new does' => {
    plan 7;
    is-deeply (1, (2, 3), 4).Map, Map.new((1 => 2, 3 => 4)), 'a nested List';
    is-deeply (1, [2, 3], 4).Map, Map.new((1 => 2, 3 => 4)), 'an Array';
    is-deeply (1, (2..3), 4).Map, Map.new((1 => 2, 3 => 4)), 'a Range';
    is-deeply ((a => 1), (b => 2, c => 3)).Map, Map.new((a => 1, b => 2, c => 3)), 'Pairs';
    is-deeply ({ a => 3 }, { b => 4 }).Map, Map.new((a => 3, b => 4)), 'Hashes';
    is (1, $(2, 3)).Map<1>.elems, 2, 'an itemized list is one value';
    throws-like { [1, (2, 3), 4].Map }, X::Hash::Store::OddNumber, 'as is an element of an Array';
}

subtest 'one element is not sorted' => {
    plan 4;
    is-deeply (5,).sort({ die 'called' }).List, (5,), 'a mapper';
    is-deeply sort({ die 'called' }, (5,)).List, (5,), 'the function';
    is-deeply (5,).sort({ die 'called' }, :k).List, (0,), 'with :k';
    is-deeply (5,).sort({ die $^a; $^b }).List, (5,), 'a comparator';
}

subtest 'categorize keeps 1 and "1" apart' => {
    plan 2;
    is ('1', 1).categorize({ $_ }).elems, 2, 'categorize';
    is ('1', 1).classify({ $_ }).elems, 2, 'classify';
}

subtest 'a Range between Bools counts numbers' => {
    plan 2;
    is-deeply (False..True).list, (0, 1), 'its elements';
    is-deeply True.minmax.map(* + 1).List, (2,), 'minmax of a Bool';
}

subtest 'collate refuses what coll has no candidate for' => {
    plan 3;
    throws-like { ('b', Str).collate }, X::Multi::NoMatch, 'a type object';
    throws-like { ('a' => 1, 'b').collate }, X::Multi::NoMatch, 'a Pair beside a Str';
    is-deeply (2, 'b', 1.5).collate.List, (1.5, 2, 'b'), 'Cools are fine';
}

subtest 'Hash.new and hash read the same' => {
    plan 2;
    is-deeply hash((1, (2..3), 4)), { 1 => 2, 3 => 4 }, 'hash of a Range among the elements';
    throws-like { Hash.new((1, [2, 3])) }, X::Hash::Store::OddNumber, 'Hash.new of an Array among them';
}
