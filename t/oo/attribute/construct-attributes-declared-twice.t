use Test;

plan 13;

subtest 'an attribute that a class and its parent declare is one of each', {
    class B1 { has $.a = "ba"; submethod BUILD { }; method of-parent { $!a } }
    class C1 is B1 { has $.a = "ca"; submethod TWEAK { $!a ~= "!" }; method of-child { $!a } }
    my $c = C1.new;
    is $c.of-parent, "ba", 'the initializer of the parent';
    is $c.of-child, "ca!", 'the initializer and the TWEAK of the child';
    is $c.a, "ca!", 'the accessor reads the one of the child';
    $c = C1.new(a => 1);
    is $c.of-parent, "ba", 'a BUILD of the parent takes no argument by itself';
    is $c.of-child, "1!", 'the child takes it';

    class B2 { has $.a = "ba"; submethod TWEAK { $!a ~= "?" }; method of-parent { $!a } }
    class C2 is B2 { has $!a = 2; method of-child { $!a } }
    $c = C2.new(a => 5);
    is $c.a, "5?", 'the accessor of the parent reads its own';
    is $c.of-child, 2, 'the private one of the child is left alone';
}

subtest 'the same through bless and a POPULATE of the class', {
    class B5 { has $.a = "b"; method of-parent { $!a } }
    class C5 is B5 { has $.a = "c" }
    is (.a, .of-parent).join(" "), "c b", 'bless without arguments' given C5.bless;
    my $same;
    class D5 is B5 {
        has $.a = "c";
        method POPULATE(|) { my $r = callsame; $same = $r === self; $r }
    }
    is (.a, .of-parent).join(" "), "c b", 'Mu.POPULATE builds both' given D5.new;
    ok $same, 'in the object it was called on';
    class E5 is B5 { has $.a = "c"; method POPULATE(|) { $!a = 7; callsame } }
    is (.a, .of-parent).join(" "), "7 b", 'a value the object has already stays' given E5.new;
    is (.a, .of-parent).join(" "), "5 5", 'an argument replaces it' given E5.new(a => 5);
}

subtest 'the metaobjects of both', {
    class B3 { has $.a = 1 }
    class C3 is B3 { has $.a = 2; submethod TWEAK { } }
    is C3.^attributes.map(*.package.^name).join(" "), "C3 B3", '.^attributes lists both';
    my $c = C3.new;
    is C3.^attributes.map(*.get_value($c)).join(" "), "2 1", 'get_value reads its own';
    C3.^attributes[1].set_value($c, 7);
    is C3.^attributes.map(*.get_value($c)).join(" "), "2 7", 'set_value writes its own';
}

subtest 'a named argument of clone reaches both', {
    class B4 { has $.a = 1; method of-parent { $!a } }
    class C4 is B4 { has $.a = 2; method of-child { $!a } }
    class D4 is B4 { has $!a = 2; method of-child { $!a } }
    given C4.new.clone(a => 5) {
        is .of-parent, 5, 'the one of the parent';
        is .of-child, 5, 'the one of the child';
    }
    given D4.new.clone(a => 5) {
        is .a, 5, 'an accessor of the parent';
        is .of-child, 2, 'a private attribute is no target';
    }
}

subtest 'an initializer that fails', {
    class F1 { has $.a = fail "f" }
    my $a = F1.new.a;
    isa-ok $a, Failure, 'an untyped attribute stores the Failure';
    $a.so;
    class F2 { has Int $.a = fail "f" }
    throws-like { F2.new }, X::TypeCheck::Assignment, 'a typed one refuses it';
}

subtest 'an initializer is checked against the declared type', {
    throws-like { my class A { has UInt $.a = "5" }; A.new },
        X::TypeCheck::Assignment, message => /'expected UInt but got Str ("5")'/, 'a subset';
    throws-like { my class A { has Num $.a = True }; A.new },
        X::TypeCheck::Assignment, message => /'expected Num but got Bool (Bool::True)'/, 'Bool';
    throws-like { my class A { has Num $.a = True; submethod TWEAK { } }; A.new },
        X::TypeCheck::Assignment, 'with a TWEAK';
    throws-like { my class A { has Num $.a = True; method new { self.bless } }; A.new },
        X::TypeCheck::Assignment, 'through bless';
    throws-like { my class A { has str $.a = Nil }; A.new },
        Exception, message => /'Cannot unbox a type object (Nil) to a str.'/, 'Nil for a native type';
    my class Fits { has UInt $.a = 5; has Real $.b = 1.5; has Cool $.c = "x" }
    is-deeply (Fits.new.a, Fits.new.b, Fits.new.c), (5, 1.5, "x"), 'one that fits';
}

subtest 'a Nil initializer beside a shaped or native array', {
    my class A { has Int $.a = Nil; has Int $.d is default(3) = Nil; has $.b = Nil; has @.l[2] }
    cmp-ok A.new.a, '===', Int, 'resets to the type object';
    is A.new.d, 3, 'or to the default';
    cmp-ok A.new.b, '===', Any, 'an untyped one to Any';
}

subtest 'coercion types', {
    my class A { has Int(Str) $.a; has Str() $.s; has Mu $.m; has $.u }
    throws-like { A.new(a => Any) }, X::TypeCheck::Assignment,
        message => /'expected Int(Str) but got Any (Any)'/, 'a type object it does not convert';
    throws-like { A.new(s => Mu) }, X::TypeCheck::Assignment,
        message => /'expected Str(Any) but got Mu (Mu)'/, 'Mu is no Any';
    is A.new(a => "42").a, 42, 'a value it converts';
    is A.^attributes.map(*.container.raku).join(" "), "Int Str Mu Any", 'what the containers start with';
}

subtest 'a hash of one value', {
    for <8>, 1|2, *, (8 but True) -> \value {
        throws-like { my %h = value }, X::Hash::Store::OddNumber, "a variable: {value.^name}";
        throws-like { my class A { has %.l }; A.new(l => value) },
            X::Hash::Store::OddNumber, "an attribute: {value.^name}";
    }
    my %h = (a => 1) | (b => 2);
    is-deeply %h, {b => 2}, 'the eigenstates of a junction are stored in turn';
    %h = (1, 2) but True;
    is-deeply %h, {"1" => 2}, 'a role on a list does not matter';
}

subtest 'errors of the arguments come before a missing required attribute', {
    my class A { has Int $.a is required; has Int $.b }
    throws-like { A.new(b => "x") }, X::TypeCheck::Assignment, 'new';
    my class A2 is A { method new(*%n) { self.bless(|%n) } }
    throws-like { A2.new(b => "x") }, X::TypeCheck::Assignment, 'bless';
    throws-like { A.new(b => 1) }, X::Attribute::Required, 'without another error';
    my class P { has $!a is required }
    throws-like { P.new(a => 1) }, X::Attribute::Required, 'an argument does not build a private one';
}

throws-like 'class CodeDefault { has &.l is default(8) }', X::TypeCheck::Attribute::Default,
    message => /"Can never assign default value Int (8) to attribute '&!l', it expects: Callable"/,
    'a default of a code attribute that is no code';

subtest 'Capture and Scheduler', {
    my class A { has $!a = 5 }
    is-deeply A.new.Capture, \(), 'an object without public attributes';
    throws-like 'Scheduler.new', Exception,
        message => /"Method 'cue' must be implemented by Scheduler"/, 'a Scheduler needs its methods';
}

subtest 'the Nil of `is default(Nil)`', {
    my class A { has $.a is default(Nil); has $.b is default(5) }
    my class B is A { has $.a }
    is B.new.raku, 'B.new(a => Any, a => Nil, b => 5)', 'declared again without it';
    ok B.new.A::a =:= Nil, 'the accessor of the parent';
    my class C is A { has $.a is default(Nil) }
    is C.new.raku, 'C.new(a => Nil, a => Nil, b => 5)', 'declared again with it';
    my class D is Proc { has $.pid }
    ok D.new.raku.contains('exitcode => Nil'), 'an attribute of a built-in parent';
}
