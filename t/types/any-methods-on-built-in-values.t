use Test;

# What the methods of `Any` and `Mu` answer on values of every kind of
# built-in type, and on a value with a role mixed in.

plan 13;

subtest '.isa reaches Any and Mu', {
    my %value =
        signature => :(Int), parameter => :(Int $a).params[0], lock => Lock.new,
        exception => X::AdHoc.new(payload => "p"), special => $*OUT.path,
        supplier => Supplier.new, backtrace => Backtrace.new, version => v1.2,
        kernel => $*KERNEL, distro => $*DISTRO;
    plan 3 * %value + 8;
    for %value.sort {
        ok .value.isa(Any), "{.key}.isa(Any)";
        ok .value.isa("Mu"), "{.key}.isa('Mu')";
        nok .value.isa(Cool), "{.key} is no Cool";
    }
    ok Signature.isa(Any), 'a type object';
    ok IO::Special.isa(Any), 'IO::Special';
    my subset Small of Int where * < 10;
    ok Small.isa(Any), 'a subset, through its base';
    ok Small.isa(Int), 'the base of a subset';
    nok any(1, 2).isa(Any), 'a Junction is no Any';
    ok any(1, 2).isa(Mu), 'a Junction is a Mu';
    nok Junction.isa(Any), 'nor is its type object';
    nok Mu.isa(Any), 'Mu is no Any';
}

subtest 'a value matches itself', {
    my class A { has $.x }
    my @value = Promise.new, Channel.new, Supplier.new, Backtrace.new, $*IN,
        A.^attributes[0], :(Int $a).params[0], X::AdHoc.new(payload => "p"), Mu.new;
    plan 2 * @value;
    for @value -> Mu $value {
        ok $value.ACCEPTS($value), "$value.^name().ACCEPTS of itself";
        nok $value.ACCEPTS(5), "$value.^name().ACCEPTS of a number";
    }
}

subtest 'a value is a list of itself', {
    plan 5;
    my $e = X::AdHoc.new(payload => "p");
    ok $e[0]:exists, 'exception[0] exists';
    ok $e[0] === $e, 'exception[0]';
    nok $e[1]:exists, 'exception[1] does not';
    ok Lock.new[0]:exists, 'lock[0] exists';
    ok $e.EXISTS-POS(0), '.EXISTS-POS';
}

subtest 'the number of an exception is the number its message reads as', {
    plan 3;
    is +X::AdHoc.new(payload => "12"), 12, 'prefix +';
    is X::AdHoc.new(payload => "12").sum, 12, '.sum';
    throws-like { X::AdHoc.new(payload => "abc") + 1 }, X::Str::Numeric, 'no number';
}

subtest 'a mixed-in role stays on the value as an item', {
    plan 9;
    my role R { method r { "r" } }
    my $v = 5 but R;
    is $v.self.r, "r", '.self';
    is $v.item.r, "r", '.item';
    is $v.head.r, "r", '.head';
    is $v.tail.r, "r", '.tail';
    is $v.max.r, "r", '.max';
    is $v.reverse[0].r, "r", '.reverse';
    is $v.sort[0].r, "r", '.sort';
    is $v.cache[0].r, "r", '.cache';
    ok (5 but False).self.not, 'a mixed-in Bool';
}

subtest 'methods on the values of a Junction', {
    plan 5;
    my $kept = any(1, 2).grep({ True });
    is $kept.elems.raku, 'any(1, 1)', '.elems of a .grep not run yet';
    is any((1, 2), (3,)).grep(* > 1).join("-").raku, 'any("2", "3")', '.join of it';
    is any((1, 2), (3, 4)).map(* + 1).elems, 1, '.map takes the Junction whole';
    my @taken = gather { any(1, 2).take };
    is @taken.elems, 1, '.take takes the Junction whole';
    ok any((1, 2), (3,)).grep(* > 1).elems == 1, 'the counts collapse';
}

subtest 'Slip', {
    plan 3;
    is slip(1, 2).deepmap(* + 1).^name, 'Slip', '.deepmap is a Slip';
    is slip(1, 2).duckmap(-> Int $x { $x + 1 }).^name, 'Slip', '.duckmap is a Slip';
    is slip(1, 2).nodemap(* + 1).^name, 'List', '.nodemap is a List';
}

subtest 'the names of a lexical enum', {
    plan 2;
    my enum Colour <red green>;
    is red.^shortname, 'Colour', '.^shortname of a value';
    is red.^name, 'Colour', '.^name of a value';
}

subtest 'roles of core types', {
    plan 3;
    is Duration.^roles.map(*.^name).join(","), 'Real,Numeric', 'Duration';
    is SetHash.^roles.map(*.^name).join(","), 'Setty,QuantHash,Associative', 'SetHash';
    is Supply.^roles.map(*.^name).join(","), 'Awaitable', 'Supply';
}

is $*OUT.path.WHICH.^name, 'ValueObjAt', 'IO::Special.WHICH';
ok (*.clone) ~~ WhateverCode, '*.clone is still a closure';
my $whatever = Whatever.new;
is $whatever.clone.^name, 'Whatever', '.clone of a Whatever';
is-deeply (1, 2).first(* > 5) // "none", "none", 'a plain list is as before';
