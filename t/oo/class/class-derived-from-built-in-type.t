use v6;
use Test;

# An object of a class derived from a built-in type (#24787). Every line was
# measured against Rakudo 2026.12.

plan 15;

subtest 'the `new` of a built-in type runs no phase of the derived class' => {
    plan 11;
    my $ran = 0;
    my class I is Int { has $.t = 7; submethod BUILD { $ran++ }; submethod TWEAK { $ran++ } }
    my $i = I.new(5);
    is $i + 1, 6, 'is Int: the value';
    nok $i.t.defined, 'is Int: no default';
    my class N is Num { has $.t = 7; submethod TWEAK { $ran++ } }
    nok N.new(5e0, :t(4)).t.defined, 'is Num: no named argument';
    my class S is Set { has $.t = 7; submethod TWEAK { $ran++ } }
    nok S.new(1, 2).t.defined, 'is Set: no default';
    my class A is Array { has $.t = 7; submethod TWEAK { $ran++ } }
    nok A.new(1, 2).t.defined, 'is Array: no default';
    my class H is Hash { has $.t = 7; submethod TWEAK { $ran++ } }
    nok H.new("a", 1).t.defined, 'is Hash: no default';
    my class R is Array { has $.t is required }
    lives-ok { R.new(1) }, 'is Array: `is required` is not asked';
    my class D is Array { has $.t is default(3) }
    is D.new(1).t, 3, 'is Array: `is default` holds';
    my class T is Array { has Int $.t = 7 }
    ok T.new(1).t === Int, 'is Array: a typed attribute is its type object';
    is $ran, 0, 'no BUILD and no TWEAK';
    my class P { has $.t = 7; submethod TWEAK { $ran++ } }
    P.new;
    is $ran, 1, 'a plain class runs its TWEAK';
}

subtest 'truth is that of the contents' => {
    plan 10;
    my class A is Array { }
    my class L is List  { }
    my class H is Hash  { }
    my class S is Seq   { }
    my class B is Bag   { }
    nok A.new, 'an empty is Array';
    ok  A.new(0), 'is Array with an element';
    nok L.new, 'an empty is List';
    nok H.new, 'an empty is Hash';
    ok  H.new("a", 0), 'is Hash with a pair';
    nok B.new, 'an empty is Bag';
    nok S.new(().iterator), 'an empty is Seq';
    ok  S.new((1, 2).iterator), 'is Seq with elements';
    my class T is Array { method Bool { True } }
    ok T.new, 'a Bool of its own wins';
    my class E is Array { method elems { 0 } }
    is E.new(1, 2).so, [1, 2].so, 'an elems of its own does not decide';
}

subtest 'methods that are `self` keep the class' => {
    plan 9;
    my class A is Array { }
    my class L is List  { }
    my class H is Hash  { }
    is A.new(1, 2).list.^name,  'A', 'Array.list';
    is A.new(1, 2).eager.^name, 'A', 'Array.eager';
    is A.new(1, 2).item.^name,  'A', 'Array.item';
    is A.new(1, 2).push(3).^name, 'A', 'Array.push';
    is A.new(1, 2).List.^name, 'List', 'Array.List';
    is L.new(1, 2).List.^name,  'L', 'List.List';
    is H.new("a", 1).hash.^name, 'H', 'Hash.hash';
    is H.new("a", 1).Hash.^name, 'H', 'Hash.Hash';
    is H.new("a", 1).Map.^name, 'Map', 'Hash.Map';
}

subtest 'a container is the number its own elems gives' => {
    plan 8;
    my class A is Array { method elems { 5 } }
    my class H is Hash  { method elems { 5 } }
    is A.new + 1, 6, 'infix +';
    is +A.new, 5, 'prefix +';
    is A.new.Int, 5, '.Int';
    is A.new.Numeric, 5, '.Numeric';
    ok A.new == 5, '==';
    is H.new + 1, 6, 'is Hash: infix +';
    is +H.new, 5, 'is Hash: prefix +';
    is H.new.Int, 5, 'is Hash: .Int';
}

{
    { my class A is Hash { } }
    my class A is Hash { }
    is A.new("a", 1) + 1, 2, 'a second lexical class of the name numifies';
}

{
    my class A is Array { }
    my $a = A.new(1, 2);
    is $a.Capture.raku, '\(1, 2)', '.Capture holds the elements';
    is Array.shape.raku, '(*,)', 'Array.shape on the type object';
    throws-like { A.new(1).no-such }, X::Method::NotFound, 'an unknown method is refused';
}

subtest 'is Pair' => {
    plan 8;
    my class A is Pair { }
    my $p = A.new("k", 2);
    my %h = $p;
    is %h<k>, 2, 'it fills a hash';
    is ($p,).Hash<k>, 2, 'in a list too';
    is $p ~ "z", "k\t2z", 'infix ~';
    is $p.Str, "k\t2", '.Str';
    ok $p === A.new("k", 2), '=== by key and value';
    nok $p === A.new("k", 3), 'another value';
    is $p cmp A.new("k", 3), Less, 'cmp';
    is $p.Pair.^name, 'A', '.Pair';
}

subtest 'is Version' => {
    plan 6;
    my class A is Version { }
    my $v = A.new("1.2.3");
    is $v.WHICH.Str, 'A|1.2.3', '.WHICH';
    ok $v === A.new("1.2.3"), '===';
    ok $v ~~ v1.2, '~~ a shorter version';
    nok $v ~~ v1.3, '~~ another';
    is $v.Version.^name, 'A', '.Version';
    is $v.raku, 'v1.2.3', '.raku';
}

subtest 'is Date' => {
    plan 5;
    my class A is Date { has $.t = 1 }
    my $d = A.new(:year(2021));
    is $d.later(:1month).Str, '2021-02-01', 'later, made from named parts';
    is $d.t, 1, 'the default';
    is $d.month, 1, 'a part left out';
    dies-ok { A.new(:year(2021), :month(2), :day(30)) }, 'no such day';
    my class B is Date { method list { (5, 6) } }
    is B.new("2021-01-01").Str, '2021-01-01', 'a list of its own is not its text';
}

subtest 'is Failure' => {
    plan 3;
    my class A is Failure { has $.t }
    my $f = A.new("boom", :t(4));
    is $f.exception.message, 'boom', 'a named argument is no part of the message';
    $f.so;
    my $g = A.new(:t(4));
    is $g.exception.message, 'Failed', 'nor all of it';
    $g.so;
    is $f.^name, 'A', 'the class';
}

{
    my class A is Instant { }
    throws-like { A.new }, X::Cannot::New, 'is Instant has no new';
}

{
    { my class A is Exception { } }
    my class A is Exception { }
    is A.new.gist, 'Unthrown A with no message', 'an exception shows the name of its class';
    { my class D is Date { } }
    my class D is Date { }
    is D.new("2020-01-02").raku, 'D.new(2020,1,2)', 'and so does a date';
}
