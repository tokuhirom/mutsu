use Test;

# #24380: binds, loops and declarations rakudo refuses that mutsu took, or
# refused with another error. Every expectation is rakudo 2026.11's.

plan 33;

sub message(Str $code) {
    CATCH { default { return .message.lines.head } }
    EVAL $code;
    'ran'
}

# `:=` to what is no container.
is message('sub f { }; f := 3'),
    'Preceding context expects a term, but found infix := instead.', 'a routine declared before';
is message('f := 3; sub f { }'),
    'Preceding context expects a term, but found infix := instead.', 'a routine declared after';
throws-like 'sub f { }; f := 3', X::Syntax::InfixInTermPosition, infix => ':=';
isnt message('no-such-name := 3'), 'ran', 'a name nothing declares';
for <pi tau e i True Empty> {
    is message("$_ := 3"), "Cannot bind to '$_' because it is a term and terms cannot be rebound",
        "the core term $_";
}
throws-like 'pi := 3', X::Bind::Rebind, target => 'pi';
is message('Nil := 3'), "Cannot bind to 'Nil' because Types cannot be rebound", 'Nil is a type';
is message('{ 1 } := 3'), 'Cannot use bind operator with this left-hand side', 'a block';
is message('my $b = { 1 } := 3'), 'Cannot use bind operator with this left-hand side',
    'a block that is a value';

# The first pass of `repeat while COND -> PARAM` passes Mu.
is message('repeat while my @a = () -> @x { last }'),
    q[Type check failed in binding to parameter '@x'; expected Positional but got Mu (Mu)], 'an array parameter';
is message('repeat while my $a = 0 -> Int $x { last }'),
    q[Type check failed in binding to parameter '$x'; expected Int but got Mu (Mu)], 'a typed one';
is message('repeat while my $a = 0 -> $x, $y { last }'),
    'Too few positionals passed; expected 2 arguments but got 1', 'two parameters';
{
    my @seen;
    my $n = 0;
    repeat while $n++ < 2 -> Mu $x { @seen.push($x.gist) }
    is @seen.join(' '), '(Mu) True True', 'a `Mu` parameter takes every pass';
}

# Two private methods of one name.
is message('my class A { multi method !p(Int) { 1 }; multi method !p(Str) { 2 } }'),
    "Private method 'p' already declared in package A", 'two multis';
is message('my class A { method !p { 1 }; multi method !p { 2 } }'),
    "Private method 'p' already declared in package A", 'a method and a multi';
is message('my class A { method !p { 1 }; method p { 2 } }'), 'ran', 'a public one beside it';

# `@x is copy` takes a Positional only.
{
    my $int = 3;
    my $pair = a => 1;
    my $seq = (1, 2).Seq;
    sub listed(@x is copy) { @x }
    sub hashed(%x is copy) { %x }
    my class C {
        method listed(@x is copy) { @x }
        method hashed(%x is copy) { %x }
    }
    throws-like { listed($int) }, X::TypeCheck::Binding::Parameter, 'an Int for an array copy';
    throws-like { listed($pair) }, X::TypeCheck::Binding::Parameter, 'a Pair for an array copy';
    throws-like { C.listed($int) }, X::TypeCheck::Binding::Parameter, 'of a method';
    throws-like { C.hashed($int) }, X::TypeCheck::Binding::Parameter, 'an Int for a hash copy';
    is-deeply listed($seq), [1, 2], 'a Seq is copied to an Array';
    is-deeply listed(1..3), [1, 2, 3], 'so is a Range';
    is-deeply hashed($pair), { a => 1 }, 'a Pair is copied to a Hash';
    is-deeply C.hashed($pair), { a => 1 }, 'of a method too';
}

# The element `ASSIGN-POS` and `ASSIGN-KEY` answer can be assigned.
{
    my @a = 1, 2;
    @a.ASSIGN-POS(0, 6) = 8;
    is-deeply @a, [8, 2], 'ASSIGN-POS';
    my %h;
    %h.ASSIGN-KEY('a', 6) = 8;
    is-deeply %h, { a => 8 }, 'ASSIGN-KEY';
}
