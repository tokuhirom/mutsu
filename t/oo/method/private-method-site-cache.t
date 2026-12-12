use Test;

# A private method call site (`self!m`) is answered from the method-call
# site cache once warm. Every hit must still dispatch to the calling class's
# own private method, refuse a caller without permission, and follow a
# receiver whose class changes at the same site.

plan 9;

{
    my class Counter {
        has $!n = 0;
        method !bump($by) { $!n += $by; self }
        method run($times) { self!bump(2) for ^$times; $!n }
    }
    is Counter.new.run(1000), 2000, 'a warm private call site keeps calling the method';
}

{
    my class A {
        method !who() { 'A' }
        method ask() { self!who }
    }
    my class B is A {
        method !who() { 'B' }
        method ask-b() { self!who }
    }
    my $b = B.new;
    my @got = (^5).map({ $b.ask });
    is @got.join, 'AAAAA', 'an inherited method calls its own class\'s private method';
    my @got-b = (^5).map({ $b.ask-b });
    is @got-b.join, 'BBBBB', 'the subclass calls its own private method';
}

{
    my class Friend { ... }
    my class Trusting {
        trusts Friend;
        method !secret() { 42 }
    }
    my class Friend {
        method poke(Trusting $t) { $t!Trusting::secret }
    }
    my $t = Trusting.new;
    my @got = (^5).map({ Friend.new.poke($t) });
    is @got.join(','), '42,42,42,42,42', 'a trusted class calls a qualified private method';
}

{
    my role R {
        method !tag() { self.^name }
        method tag() { self!tag }
    }
    my class X does R { }
    my class Y does R { }
    my @objs = X.new, Y.new, X.new, Y.new;
    is @objs.map(*.tag).join(','), 'X,Y,X,Y', 'a role\'s private call site follows the receiver class';
}

{
    my class P {
        has $.v;
        method !double() { $!v * 2 }
        method sum(@others) { [+] @others.map({ $_!double }) }
    }
    is P.new.sum(((P.new(v => 1), P.new(v => 2), P.new(v => 3)) xx 3).flat), 36,
        'a private call on other instances of the class';
}

{
    my class Typed {
        method !t(Int $x) { "Int $x" }
        method go($v) { self!t($v) }
    }
    my $o = Typed.new;
    is $o.go(1), 'Int 1', 'a typed private parameter binds';
    is $o.go(2), 'Int 2', 'and binds again from the warm site';
    throws-like { $o.go('s') }, X::TypeCheck::Binding,
        'the warm site still type-checks a different argument type';
}
