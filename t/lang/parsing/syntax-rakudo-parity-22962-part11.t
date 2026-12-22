use Test;

# Constructs rakudo 2026.11 accepts and mutsu's parser refused (#22962, part 11).

plan 41;

# A bare `&` is an anonymous code container.
is (&).^name, 'Callable', 'a bare & in the mainline';
{
    my $r = do { & };
    ok $r ~~ Callable, 'a bare & is an anonymous code container';
    is (&, 1)[0].^name, 'Callable', 'and holds the Callable type object';
    is (Int & Str).raku, 'all(Int, Str)', 'the & before a term is still the junction';
    my $seen = 0;
    if 1 ~~ Int && 2 { $seen = 1 }
    is $seen, 1, '&& after a type name is still the infix';
}

# `has` as a term, with an infix after it.
{
    class HasTerm { has $.v but True; has $.w = 3 }
    is HasTerm.^attributes.map(*.name).join(' '), '$!v $!w', 'has $.v but True declares $.v';
    is HasTerm.new(v => 5).v, 5, 'the attribute works';
    dies-ok { EVAL 'class NoIndex { has $.x is rw [1] }' }, 'has $.x is rw [1] is not a subscript';
    dies-ok { EVAL 'class NoCall { has $.x (1) }' }, 'has $.x (1) is not a call';
}

# `will PHASE BLOCK` on a routine goes to trait_mod:<will>.
{
    my @seen;
    multi trait_mod:<will>(Routine:D $r, $block, :$prefix!) {
        @seen.push: $r.name ~ '=' ~ $block();
    }
    sub s will prefix { "p-" } { "m" }
    class K { method m will prefix { "q-" } { "n" } }
    is s(), 'm', 'a sub with a will trait runs';
    is K.m, 'n', 'a method with a will trait runs';
    is @seen.sort.join(','), 'm=q-,s=p-', 'trait_mod:<will> saw the routine and its block';
}
throws-like 'sub s will no-such-phase { 1 } { 2 }', Exception, 'an unclaimed will trait dies';

# A method name may end in an empty `::` part.
{
    class Who { method m { Who.WHO::<a> } }
    dies-ok { Who.m }, '.WHO::<a> parses, and dies when it runs';
}

# The comma under the `S` metaoperator.
{
    my @a = 1 S, 2 S, 3;
    is-deeply @a, [1, 2, 3], '@a = 1 S, 2 S, 3';
    is-deeply (1 S, 2 + 3), (1, 5), '(1 S, 2 + 3)';
    is-deeply (1 S, ), (1,), 'a trailing S,';
    is-deeply (1 S, 2 Z 3 S, 4).List, ((1, 3), (2, 4)), 'Z is looser than S,';
    sub count(*@a, |c) { @a.elems }
    is count(1 S, 2), 2, 'S, in an argument list';
    sub one($l) { $l.elems }
    is (one 1 S, 2), 2, 'S, makes one list argument';
    my ($p, $q) = 1 S, 2;
    is $q, 2, 'a list assignment takes it whole';
    throws-like '1 S, 2, 3', X::Syntax::NonListAssociative, 'S, does not mix with ,';
    throws-like '1, 2 S, 3', X::Syntax::NonListAssociative, 'nor after one';
    is-deeply (4, 1 Z 2 S, 3).List, ((4, 2), (1, 3)), 'a comma list on the other side of Z may';
}

# A method name that ends with `::`.
ok Q|class WhoOnly { }; WhoOnly.WHO::<a>|.AST.raku.contains('EmptyEdge'), 'C.WHO:: ends with an empty name part';

# A method name with an empty colonpair value.
{
    class Pairy { method a:x() { 5 } }
    is Pairy.^methods(:local).map(*.name).grep(/^a/).join, 'a:x<>', 'method a:x() is named a:x<>';
}

# Type captures with a sub-signature or a trait of their own.
{
    sub f(::T is copy) { T }
    is f(3).^name, 'Int', '::T is copy';
    sub g(::T where Int) { T }
    is g(3).^name, 'Int', '::T where Int';
    role R[::T is copy] { method m { T } }
    is R[5].new.m.^name, 'Int', 'a role parameter ::T is copy';
    role Sub1[::T (Int)] { }
    ok Sub1 ~~ Sub1, "role Sub1[::T (Int)]";
    ok Q|role AstOnly[::T (Int)] { }|.AST.raku.contains('sub-signature'), 'its .AST has the sub-signature';
    ok Q|role AstOnly[::T is copy] { }|.AST.raku.contains('Trait::Is'), 'its .AST has the trait';
}

# `infix:<{>`.
{
    sub infix:<{>($a, $b) { $a + $b }
    my $x = 1 { 2;
    is $x, 3, 'my $x = 1 { 2';
    my @l = 1, 2 { 3;
    is-deeply @l, [1, 5], 'it binds tighter than the comma';
    my $p = (1 { 2);
    is $p, 3, 'inside parentheses';
    my $r = 0;
    if 1 { $r = 7 }
    is $r, 7, 'the { of an if header is still its block';
    for 1 { $r = $_ }
    is $r, 1, 'and that of a for header';
    sub ten($v) { $v * 10 }
    my $c = ten 5 { 2;
    is $c, 52, 'it applies to a listop call, not to its argument';
}

# `whenever` as a term.
{
    my $name;
    my @got;
    react {
        $name = (whenever Supply.from-list(1, 2) { @got.push: $_ }).^name;
        (whenever Supply.from-list(9) { }).close;
    }
    is $name, 'Tap', '(whenever ...) is its Tap';
    is-deeply @got, [1, 2], 'and its block runs';
    react { my @t = (whenever 1 { }), (whenever 2 { }); $name = @t.elems }
    is $name, 2, 'a list of them';
}
