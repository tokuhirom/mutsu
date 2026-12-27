use Test;

# Typed hashes, Maps and shaped hashes: the keys they show and the changes
# they refuse (#24928), checked against rakudo 2026.11.

plan 13;

subtest 'an object hash shows its own keys', {
    plan 5;
    my %h{Rat} = 1.5 => 1;
    is %h.join(","), "1.5\t1", '.join of Rat keys';
    my %s{Str:D} = a => 1;
    is %s.join("-"), "a\t1", '.join of Str:D keys';
    my %m{Mu};
    %m{"1"} = 6;
    is %m.join(","), "1\t6", '.join of Mu keys';
    class K { method Str { "kk" } }
    my %k{Mu};
    %k{K.new} = 1;
    is %k.join(","), "kk\t1", '.join asks an object for its Str';
    my %i{Int} = 1 => 2;
    --«%i;
    is-deeply %i.keys.List, (1,), '--« keeps the keys';
}

subtest 'the key an adverb reports', {
    plan 4;
    my %h = 1 => 4;
    is-deeply %h<1>:k, <1>, '%h<1>:k is an allomorph';
    is-deeply %h{"1"}:k, "1", '%h{"1"}:k is a Str';
    is-deeply %h{1}:k, 1, '%h{1}:k is an Int';
    is-deeply (%h{*}:k).List, ("1",), '%h{*}:k is a Str';
}

subtest 'a hyper prefix answers a hash of the same type', {
    plan 4;
    my Int:D %h = a => 4;
    my %n := -«%h;
    is %n.^name, 'Hash[Int:D]', 'element type';
    is-deeply %n<a>, -4, 'value';
    my %d is default(3) = a => 1;
    is-deeply (-«%d)<z>, Any, 'but not its default';
    my Str %s = a => "1";
    throws-like { +«%s }, X::TypeCheck::Assignment, 'a value of another type';
}

subtest 'a Map stays as it is', {
    plan 6;
    my %m is Map = a => 1, b => 2;
    dies-ok { undefine %m }, 'undefine';
    dies-ok { %m .= grep(*.value > 1) }, '.= grep';
    dies-ok { %m (|)= <x> }, '(|)=';
    throws-like { %m.BIND-KEY("a", 5) }, X::Bind, '.BIND-KEY';
    throws-like { %m.classify-list(* %% 2, 1, 2) }, X::Method::NotFound, '.classify-list';
    is-deeply %m, Map.new((a => 1, b => 2)), 'unchanged';
}

subtest 'a set in a % variable stays as it is', {
    plan 2;
    my %s is Set = <a b>;
    dies-ok { undefine %s }, 'undefine';
    is-deeply %s.Set, set(<a b>), 'unchanged';
}

subtest 'a chained store checks the first key', {
    plan 5;
    my %h{Rat} = 1.5 => 1;
    throws-like { %h<a><b> = 1 }, X::TypeCheck::Binding::Parameter, '%h<a><b> = 1';
    throws-like { %h<k>.push(5) }, X::TypeCheck::Binding::Parameter, '%h<k>.push';
    is %h.elems, 1, 'nothing was added';
    my Int %i{Str} = x => 1;
    throws-like { %i<c>[2] = 1 }, X::TypeCheck::Assignment, 'an Array in a hash of Int';
    is-deeply %i.keys.List, ("x",), 'nor here';
}

subtest 'a chained store into the default', {
    plan 3;
    my %h is default(7) = a => 1;
    throws-like { %h<c>[2] = 1 }, X::OutOfRange, 'an index past the one item';
    dies-ok { %h<c><d> = 1 }, 'a key';
    is-deeply %h.keys.List, ("a",), 'nothing was added';
}

subtest 'classify-list checks what it files', {
    plan 6;
    my Str %h = a => "x";
    throws-like { %h.classify-list(* %% 2, 1, 2, 3) }, X::TypeCheck::Assignment,
        'a bucket in a hash of Str', message => /"%h\{'False'}"/;
    my %k{Str:D};
    throws-like { %k.classify-list(* %% 2, 1, 2, 3) }, X::TypeCheck::Binding::Parameter,
        'a Bool key';
    my %v = False => 5;
    throws-like { %v.classify-list(* %% 2, 1, 2, 3) }, X::Multi::NoMatch, 'an entry with a value';
    throws-like { (1, 2, 3).classify(* %% 2, :into(my Int %)) }, X::TypeCheck::Assignment, ':into';
    my Array %a;
    %a.classify-list(* %% 2, 1, 2, 3);
    is-deeply %a<False>.List, (1, 3), 'a hash of Array takes them';
    my %u = False => Int;
    %u.classify-list(* %% 2, 1, 3);
    is-deeply %u<False>.List, (1, 3), 'an undefined value is replaced';
}

subtest 'push onto a typed hash', {
    plan 5;
    my Int %h;
    throws-like { %h.push("a" => "x") }, X::TypeCheck::Assignment, 'a value',
        message => /"%h\{'a'}"/;
    throws-like { %h.push("a", 1, "a", 2) }, X::TypeCheck::Assignment, 'the same new key twice';
    my Int %o = a => 1;
    throws-like { %o.append("a" => 2) }, X::TypeCheck::Assignment, 'an existing key';
    is-deeply %o<a>, 1, 'unchanged';
    my Array %a = a => [1];
    %a.push("a" => 5);
    is-deeply %a<a>.List, (1, 5), 'a hash of Array grows its element';
}

subtest 'one key of a shaped hash', {
    plan 4;
    my %h{Str;Int};
    throws-like { %h.push("a" => 5) }, Exception, '.push', message => /'2 dimension hash'/;
    throws-like { %h.STORE((p => 1)) }, Exception, '.STORE', message => /'2 dimension hash'/;
    throws-like { %h<a><b> = 1 }, Exception, '%h<a><b> = 1', message => /'Type List'/;
    is %h.elems, 0, 'nothing was added';
}

subtest 'every entry of a shaped hash', {
    plan 6;
    my %h{Str;Int};
    is-deeply %h{*}, (), '%h{*} of an empty one';
    %h{"a";1} = 5;
    is-deeply %h{*}, (5,), '%h{*}';
    is-deeply %h{**}, (5,), '%h{**}';
    is-deeply %h{*}:exists, (True,), ':exists';
    is-deeply (%h{*}:k)[0].List, ("a", 1), ':k';
    %h{*}:delete;
    is %h.elems, 0, ':delete';
}

subtest 'the type of a container object', {
    plan 3;
    my Int %h;
    my Int @a;
    my %k{Rat};
    is %h.VAR.^name, 'Hash[Int]', 'a typed hash';
    is @a.VAR.^name, 'Array[Int]', 'a typed array';
    is %k.VAR.^name, 'Hash[Any,Rat]', 'an object hash';
}

is-deeply (my %e is default(7)).join(","), "", 'an empty hash joins to nothing';
