use Test;
# Default values, same-named attributes of a parent and a child, twiddled
# clones and role submethods, as Rakudo constructs them (#26014).

plan 27;

# a default value of a `$` attribute is the value itself
{
    my @log;
    my class A { has $.a = @log; method m { @log.push("x") } }
    my $o = A.new;
    $o.m;
    is-deeply $o.a.Array, ["x"], 'a $ attribute shares the array of its default';
    my class B { has @.a = @log }
    my $b = B.new;
    @log.push("y");
    is-deeply $b.a, ["x"], 'an @ attribute copies it';
}

# `is default` beside a BUILD
{
    my @seen;
    my class A { has $.a is default(3); submethod BUILD { @seen.push($!a) } }
    is A.new.a, 3, 'is default is the value of an untouched attribute';
    is A.bless.a, 3, '... through bless';
    my class B { has Int $.a is default(3) = 5; submethod BUILD { @seen.push($!a) } }
    is B.new.a, 5, 'the initializer runs after BUILD';
    is B.bless.a, 5, '... through bless';
    is-deeply @seen, [3, 3, 3, 3], 'BUILD sees the default of the container';
}

# an element type beside a BUILD
{
    my class A { has Int @.a = 1, 2; has Int %.h = :k(1); submethod BUILD { } }
    is-deeply A.new.a, Array[Int].new(1, 2), 'typed array beside BUILD';
    is-deeply A.bless.a, Array[Int].new(1, 2), '... through bless';
    is A.bless.h.of, Int, 'typed hash through bless';
}

# a parent and a child with an attribute of the same name
{
    my class P { has $.c is rw = 8; method pc { $!c } }
    my class C is P { has Int $!c = 2; method cc { $!c } }
    my $o = C.new;
    $o.c = "y";
    is $o.c, "y", 'the accessor of the parent takes what its attribute takes';
    is $o.pc, "y", '... and writes its attribute';
    is $o.cc, 2, '... not the private one of the child';
    is C.bless.c, 8, 'initializer of the parent, bless';

    my class Q { has @.c; method s { @!c = 14, "x" } }
    my class D is Q { has Int @!c }
    my $d = D.new;
    lives-ok { $d.s }, 'a private @ attribute of the child does not type the one of the parent';
    is-deeply $d.c, [14, "x"], '... and the accessor answers an untyped array';
}

# required
{
    my class P { has Str $.b is required; submethod BUILD(:$b) { } }
    my class C is P { has $!b }
    throws-like { C.new(b => 1) }, X::Attribute::Required, 'required in a parent, left alone by its BUILD';
    my class D is P { has Int $.b = 4 }
    throws-like { D.bless(b => 1) }, X::Attribute::Required, '... through bless, with a public attribute in the child';
}

# clone
{
    my class A { has Int @.a = 1; has $.s is rw; has Int $.n = 1 }
    my $o = A.new;
    throws-like { $o.clone(n => "x") }, X::TypeCheck::Assignment, 'a twiddle is checked';
    is-deeply $o.clone(a => (3, 4)).a, Array[Int].new(3, 4), 'a twiddled @ attribute keeps its type';
    is $o.clone(s => (7, 8)).s.raku, '$(7, 8)', 'a twiddled $ attribute holds an item';
    my class P { has $.c }
    my class C is P { has Int $!c = 3; method cc { $!c } }
    my $c = C.new(c => 5).clone(c => "z");
    is $c.c, "z", 'a twiddle goes to the public attribute of the parent';
    is $c.cc, 3, '... and leaves the private one of the child';
}

# submethods of roles that do other roles
{
    my @log;
    my role R1 { submethod TWEAK { @log.push("R1") } }
    my role R2 does R1 { method TWEAK { @log.push("R2") } }
    my role R3 does R2 { }
    my class C does R2 { }
    C.new;
    is-deeply @log, ["R2"], 'a method TWEAK replaces the submethod of a role further up';
    @log = ();
    my class D does R3 { }
    D.new;
    is-deeply @log, ["R2"], '... through one more role';
    @log = ();
    my role R4 does R1 { }
    my class E does R4 { }
    E.new;
    is-deeply @log, ["R1"], 'a submethod alone runs';
    @log = ();
    my class P { method TWEAK { @log.push("P") } }
    my class F is P does R1 { }
    F.new;
    is-deeply @log, ["P", "R1"], 'a method of a parent does not run it twice';
}
