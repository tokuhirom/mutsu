use Test;

# `:as`, `deepmap`, object hashes, typed hashes and endless reductions.

plan 41;

is-deeply (1, 2, 3).classify(* %% 2, :as({ Empty })){False}.elems, 0, 'an Empty of :as adds nothing';
is-deeply (1, 2, 3).classify(* %% 2, :as({ Empty })).keys.sort.List, (False, True), 'but makes the bucket';
is-deeply (1, 2, 3).classify(* %% 2, :as({ slip($_, 0) })){False}, [1, 0, 3, 0], 'a slip of :as is flattened';
is-deeply (1, 2).categorize({ <a b> }, :as({ slip($_, 0) }))<b>, [1, 0, 2, 0], 'also by categorize';
is (1, 2).classify({ ("x", $_) }, :as({ Empty }))<x>{1}.elems, 0, 'and in a nested bucket';
{
    my %h;
    %h.classify-list(* %% 2, 1, 2, 3, :as({ slip($_, 0) }));
    is-deeply %h<False>, [1, 0, 3, 0], 'and by classify-list';
    my %n = a => 1;
    throws-like { %n.classify-list({ .Str.comb }, <ab ac>) }, X::AdHoc,
        message => /'Type Int does not support associative indexing'/, 'a bucket path does not replace a value';
    is-deeply %n, %(a => 1), 'which stays';
}

is-deeply 0.deepmap({ slip($_, 0) }), (0, 0), 'deepmap flattens the slip of one item';
is-deeply [[1, 2], [3]].deepmap({ Nil }), [[Any, Any], [Any]], 'an array has no Nil in it';

{
    my %any{Any} = (1 => 2, "a" => 3);
    ok "a" ~~ %any, 'an object hash finds a Str key';
    ok 1 ~~ %any, 'and an Int key';
    nok "1" ~~ %any, 'by identity';
    ok (5, 1) ~~ %any, 'or one of a list';
    my %int{Int} = 1 => 2;
    ok %int.ACCEPTS(1), 'ACCEPTS too';
}

{
    my Int %h = a => 1;
    throws-like { %h».Str }, X::TypeCheck::Assignment, 'a hyper method cannot store a Str in an Int hash';
    throws-like { %h».&{ "x" } }, X::TypeCheck::Assignment, 'nor can a hyper block';
    throws-like { %h.deepmap(*.Str) }, X::TypeCheck::Assignment, 'nor deepmap';
    is-deeply %h».succ.of, Int, 'the answer has the type of the hash';
    my %plain = a => 1;
    is-deeply %plain».Str, %(a => "1"), 'an untyped hash takes anything';
}

is ([+] 1..*), Inf, '[+] of an endless range';
is ([+] -5..*), Inf, 'from a negative number';
is ([max] 1..*), Inf, '[max]';
is ([min] 3..*), 3, '[min]';
is (1..*).reduce(&infix:<+>), Inf, '.reduce(&[+])';
is ([+] 1..4), 10, 'a range that ends is added up';
throws-like { (1..*).nodemap(* + 1) }, X::Cannot::Lazy, 'nodemap refuses a lazy list';

{
    my $texts;
    quietly $texts = (1, Int).any.Str;
    is $texts.raku, 'any("1", "")', 'an undefined eigenstate keeps the junction';
}

is-deeply (1, 1, 2, 3).squish(:as(*.Str)).head(2.7).List, (1, 2), 'a fractional count of an unread Seq';
is-deeply Seq.new((1, 2, 3).iterator).head("2").List, (1, 2), 'and a Str count';
throws-like { my $s = (1, 2).grep(True) }, X::Match::Bool, 'grep(True) fails at the call';
{
    my $first = (1, 2).first(True);
    ok $first ~~ Failure, 'first(True) is a Failure';
    $first.so;
}
is <a>.SetHash.pairs.raku, '(:a(Bool::True),).Seq', 'the value of a SetHash pair is a container';
is-deeply :10[5, "."], 5, 'a dot without digits after it leaves an Int';

# A hash or an array has no element `Nil`: it holds its element type instead.
{
    my Int %h = a => 1, b => 2;
    is-deeply %h.deepmap({ $_ > 1 ?? $_ !! Nil })<a>, Int, 'deepmap: Nil in a typed hash';
    is-deeply %h.duckmap({ $_ > 1 ?? $_ !! Nil })<a>, Int, 'duckmap: Nil in a typed hash';
    is-deeply %h.nodemap({ $_ > 1 ?? $_ !! Nil })<a>, Int, 'nodemap: Nil in a typed hash';
    my %plain = a => 1;
    is %plain.deepmap({ Nil }).raku, '{:a(Any)}', 'deepmap: Nil in a plain hash';
    ok Map.new((a => 1)).deepmap({ Nil })<a> === Nil, 'deepmap: a Map keeps Nil';
    my Int @a = 1, 2;
    is @a.deepmap({ Nil }).raku, 'Array[Int].new(Int, Int)', 'deepmap: Nil in a typed array';
    is [1, 2].deepmap({ Nil }).raku, '[Any, Any]', 'deepmap: Nil in a plain array';
}
