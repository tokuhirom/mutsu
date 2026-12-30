use Test;

# #25726: what `.wrap` takes, what `nextcallee` answers, and calls of the
# dispatch routines that can never work.

plan 22;

sub message(&code) { { code(); CATCH { default { return .message } } }; 'lives' }
sub refused($code) { { EVAL $code; CATCH { default { return .message.lines.head } } }; 'lives' }

sub f($a?) { 'f' }
like message({ &f.wrap(5) }), /'expected Callable but got Int'/, 'a wrapper is Callable';
like message({ &f.wrap() }), /'Too few positionals'/, 'no wrapper';
like message({ &f.wrap({;}, {;}) }), /'Too many positionals'/, 'two wrappers';
is f(), 'f', 'the refused ones wrap nothing';

{
    sub g(*%n) { 'g' }
    my $h = &g.wrap({ callsame() });
    like message({ g(:x) }), /"Unexpected named argument 'x' passed"/,
        'a block without a signature takes no named argument';
    is g(), 'g', '... and works without';
    &g.unwrap($h);
    &g.wrap(-> |c { callsame() });
    is g(:x), 'g', 'a pointy block with a capture takes it';
}
{
    sub g(*%n) { %n<x> }
    &g.wrap({ %_<x> ~ callsame() });
    is g(:x<1>), '11', 'a block that reads %_ takes it';
}

{
    my class A { method m { 'A' } }
    my class B is A { method m { nextcallee() } }
    my class C is B { method m { nextcallee()(self) } }
    is B.new.m.^name, 'Method', 'nextcallee in a method is a Method';
    is B.new.m.package.^name, 'A', '... of the class that declares it';
    is B.new.m.name, 'm', '... with its name';
    is B.new.m()(B.new), 'A', '... that can be called';
    my class D is A { method m { nextcallee.assuming(self) } }
    is D.new.m()(), 'A', '... and primed with .assuming';
    is C.new.m.package.^name, 'A', 'the chain goes on in the callee';
}

{
    my class A { method m($x) { "A$x" } }
    my class B is A { method m($x) { "B" ~ callsame } }
    my class C is B {
        method m($x) { my &n = nextcallee; "C" ~ (1, 2).map(&n.assuming(self)).join }
    }
    my class D is C {
        method m($x) { my &n = nextcallee; "D" ~ n(self, $x) ~ [&n][0](self, 7) ~ self.&n(8) }
    }
    is D.new.m(1), 'DCBA1BA2CBA1BA2CBA1BA2', 'the chain goes on however the callee is called';
}

for <callsame nextsame nextcallee> -> $name {
    is refused("sub \{ $name\(5) }"),
        "Calling $name\(Int) will never work with declared signature ()", "$name takes nothing";
}
is refused('sub { lastcall(5) }'),
    'Calling lastcall(Int) will never work with declared signature ( --> Bool::True)', 'lastcall';
is refused('sub { make() }'),
    'Calling make() will never work with declared signature (Mu \made)', 'make';
is refused('sub { emit 1, 2 }'),
    'Calling emit(Int, Int) will never work with declared signature (Mu \value --> Nil)', 'emit';
is refused('sub callsame($x) { $x }; callsame(5)'), 'lives', 'an own sub of that name';
