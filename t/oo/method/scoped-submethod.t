use Test;

# A `my` or `our` submethod is a routine, and no method of its class (#25252).
plan 13;

class A {
    my submethod p { 9 }
    my submethod add($x) { $x ~ self.^name }
    submethod q { 2 }
    method by-reference { self.&p }
    method by-call { p(self) }
    method with-argument { add(self, 3) }
    method kind { &p.^name }
}
is A.new.by-reference, 9, '`self.&p`';
is A.new.by-call, 9, '`p(self)`';
is A.new.with-argument, '3A', 'an argument beside the invocant';
is A.new.kind, 'Submethod', 'the routine is a Submethod';
dies-ok { A.new.p }, 'no method call finds it';
is A.new.q, 2, 'a plain submethod is still a method';
nok A.^methods(:local).map(*.name).first('p'), '`.^methods` does not list it';

class B { our submethod p { 1 } }
is B::p(B.new), 1, 'an `our submethod` by its full name';

role R { my submethod p { 1 }; submethod q { 2 }; method m { self.&p } }
class C does R { }
is C.new.m, 1, 'in a role';
is C.new.q, 2, 'beside a submethod the role gives';
dies-ok { C.new.p }, 'the role gives no such method';

class D { my submethod p { 1 }; submethod p { 2 }; method m { self.p, self.&p } }
is-deeply D.new.m, (2, 1), 'a routine and a submethod of one name';

class E { my multi submethod p(1) { 1 }; our multi submethod r(1) { 1 } }
nok E.^methods(:local).map(*.name).first('p'), '`my multi submethod` is accepted';
