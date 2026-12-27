use v6;
use Test;

# Rows of rakudo's own test files (t/02-rakudo), fifteenth part.

plan 32;

# A statement after `try` stands in the enclosing scope.
try my \term = 5;
is term, 5, 'a term declared under try';
try my class UnderTry { method m { 6 } };
is UnderTry.m, 6, 'a class declared under try';
try my constant under-try = 7;
is under-try, 7, 'a constant declared under try';
try my sub routine-under-try { 8 };
is routine-under-try, 8, 'a sub declared under try';
try my enum EnumUnderTry <one-under-try two-under-try>;
is two-under-try.value, 1, 'an enum value declared under try';
try my subset SubsetUnderTry of Int;
ok 5 ~~ SubsetUnderTry, 'a subset declared under try';
try my (::T, $x) := (Int, 5);
is T.^name ~ $x, 'Int5', 'a type capture bound under try';
try my (::U) := \(Str);
is U.^name, 'Str', 'a type capture alone bound under try';
sub in-a-routine { try my \inner = 9; inner }
is in-a-routine, 9, 'a term declared under try in a routine';

# A composed function is a `&` argument of a role.
role WithCode[&c] {
    has $.attribute = c(3);
    method call { c(3) }
}
class ComposedWhatever does WithCode[*.succ o *.succ] { }
is ComposedWhatever.call, 5, 'a composed WhateverCode as a role argument';
is ComposedWhatever.new.attribute, 5, 'it is there for an attribute default';
class ComposedRing does WithCode[*.succ ∘ *.abs] { }
is ComposedRing.call, 4, 'composed with the ring operator';
is (1 but WithCode[*.succ o *.succ]).call, 5, 'in a mixin';

# A method trait sees the methods declared before its own.
my @seen;
multi trait_mod:<is>(Method:D $m, :$seen!) {
    my $package = $*PACKAGE;
    @seen.push: %(
        listed   => $package.^methods(:local)>>.name.sort.join(' '),
        table    => $package.^method_table.keys.sort.join(' '),
        earlier  => $package.^declares_method('a').so,
        own      => $package.^declares_method($m.name).so,
        lookup   => $package.^lookup('a').^name,
        lookup-own => $package.^lookup($m.name).^name,
    );
}
class SeenInClass { method a { }; method b is seen { 4 } }
is @seen[0]<listed>, 'a', 'a class: .^methods';
is @seen[0]<table>, 'a', 'a class: .^method_table';
ok @seen[0]<earlier>, 'a class: an earlier method is declared';
nok @seen[0]<own>, 'a class: its own is not yet';
is @seen[0]<lookup lookup-own>, 'Method Mu', 'a class: .^lookup';
is SeenInClass.b, 4, 'the method is there afterwards';
role SeenInRole { method a { }; method b is seen { 4 } }
is @seen[1]<listed>, 'a', 'a role: .^methods';
is @seen[1]<table>, 'a', 'a role: .^method_table';
is @seen[1]<earlier own>, 'True False', 'a role: .^declares_method';
is @seen[1]<lookup lookup-own>, 'Method Mu', 'a role: .^lookup';
is SeenInRole.b, 4, 'the role method is there afterwards';

# An EVAL in a BEGIN block of a class compiles in that class.
{
    my $package;
    class EvalInBegin {
        BEGIN { $package = EVAL Q[$?PACKAGE] }
        BEGIN { EVAL Q[our sub made { "made" }] }
    }
    is $package.^name, 'EvalInBegin', 'EVAL in a BEGIN block of a class';
    is EvalInBegin::made(), 'made', 'an our sub it declares is the class\'s';
}

# An EVAL with a context compiles in the package of that context.
class ContextOfEval {
    our sub core { (EVAL Q[$?PACKAGE], context => CORE::).^name }
    our sub caller { (EVAL Q[$?PACKAGE], context => CALLER::).^name }
    our sub second { (EVAL Q[$?PACKAGE], context => CALLER::CALLER::).^name }
}
is ContextOfEval::core(), 'GLOBAL', 'the setting is outside every package';
my $from-body;
class CallsFromBody {
    $from-body = ContextOfEval::caller();
    method m { ContextOfEval::second() }
}
is $from-body, 'CallsFromBody', 'called from the body of a class';
class CallsFromMethod { method m { CallsFromBody.m } }
is CallsFromMethod.m, 'CallsFromMethod', 'the caller of the caller';

# Wrapping a method in one of its traits.
{
    multi trait_mod:<is>(Method:D $m, :$raised!) { $m.wrap(method { callsame() + 1 }) }
    class WrapsInTrait { method b is raised { 4 } }
    is WrapsInTrait.b, 5, 'a trait that wraps its method';
}

# A package declaration that begins a list is its first element.
is-deeply EVAL(Q[package InAList { 7 }, 5])>>.raku.List, ('InAList', '5'), 'package P { }, 5';
is do { module InAList2 { }, 5 }.elems, 2, 'module M { }, 5';
