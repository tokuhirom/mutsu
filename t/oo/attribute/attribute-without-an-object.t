use v6.d;
use Test;

# `$!x` where there is no object, or only a type object (#23519, #23534).
plan 11;

throws-like { EVAL '$!x' }, X::Syntax::NoSelf, variable => '$!x', '`$!x` in the mainline';
throws-like { EVAL '@!a' }, X::Syntax::NoSelf, variable => '@!a', '`@!a` in the mainline';

class A {
    has $!s; has @!a; has %!h;
    method read { $!s }
    method incr { $!s++ }
    method store { $!s = 1 }
    method push { @!a.push(1) }
    method elem { @!a[0] = 1 }
    method key { %!h<a> = 1 }
    method ok { $!s = 4; $!s++; @!a[1] = 2; %!h<k> = 3; "$!s {@!a.elems} %!h<k>" }
}
for <read incr store push elem key> -> $name {
    throws-like { A."$name"() }, Exception,
        message => /'Cannot look up attributes in a A type object'/, "$name on the type object";
}
is A.new.ok, '5 2 3', 'an object still stores';

class Outer { has $.v = 3; method m { my $f = { $!v }; $f() } }
is Outer.new.m, 3, 'a closure in a method reads the attribute';
is (class { has $.w = 2; method m { $!w } }).new.m, 2, 'an anonymous class too';
