use Test;

# A parent and a child that both do a role each run its construction
# submethods on their own private attributes (#26002).

plan 9;

{
    my role R { has $!x = 1; submethod BUILD { $!x = 4 }; method g { $!x } }
    my class P does R { }
    my class C is P does R { }
    my $c = C.new;
    is-deeply ($c.g, $c.P::g), (4, 4), 'BUILD sets the attribute of each class';
}

{
    my role R { has $!x; submethod TWEAK { $!x = ($!x // 0) + 1 }; method g { $!x } }
    my class P does R { }
    my class Q is P { }
    my class C is Q does R { }
    my $c = C.new;
    is-deeply ($c.g, $c.P::g), (1, 1), 'TWEAK changes the attribute of each class';
}

{
    my role R { has $!x; submethod BUILD(:$x) { $!x = $x }; method g { $!x } }
    my class P does R { }
    my class C is P does R { }
    my $c = C.new(:x(3));
    is-deeply ($c.g, $c.P::g), (3, 3), 'an argument of BUILD reaches both';
}

{
    my role R { has @!x; has %!y; submethod TWEAK { @!x.push(1); %!y<a>++ }; method g { @!x.elems, %!y<a> } }
    my class P does R { }
    my class C is P does R { }
    my $c = C.new;
    is-deeply ($c.g, $c.P::g), ((1, 1), (1, 1)), 'an array and a hash attribute';
}

{
    my role R[$n] { has $!x; submethod TWEAK { $!x = ($!x // 0) + $n }; method g { $!x } }
    my class P does R[2] { }
    my class C is P does R[3] { }
    my $c = C.new;
    is-deeply ($c.g, $c.P::g), (3, 2), 'each composition has its own argument';
}

{
    my role R { has $!x; submethod TWEAK { my &f = { $!x = ($!x // 0) + 1 }; f() }; method g { $!x } }
    my class P does R { }
    my class C is P does R { }
    my $c = C.new;
    is-deeply ($c.g, $c.P::g), (1, 1), 'a closure in the submethod';
}

{
    my role R { has $!x; submethod TWEAK { self!s }; method !s { $!x = ($!x // 0) + 1 }; method g { $!x } }
    my class P does R { }
    my $c = P.new;
    is $c.g, 1, 'a private method called by the submethod';
}

{
    my role R { has $!x; submethod BUILD { $!x = ::?CLASS.^name }; method g { $!x } }
    my class P does R { }
    my class C is P does R { }
    my $c = C.new;
    is-deeply ($c.g, $c.P::g), ('C', 'P'), '::?CLASS in the submethod is the composing class';
}

{
    my role R { has $!x; submethod BUILD { $!x = 4 }; method g { $!x } }
    my role S does R { }
    my class P does S { }
    my class C is P does S { }
    my $c = C.new;
    is-deeply ($c.g, $c.P::g), (4, 4), 'a role that the composed role does';
}
