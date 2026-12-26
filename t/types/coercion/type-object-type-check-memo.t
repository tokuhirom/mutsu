use Test;

# The answer to "does this type object match that type" is remembered per pair
# of types. A type declared later, a definedness smiley, a subset, a type
# capture and a lexical type of the same name must not see a stale one.

plan 19;

role R { }
class A { }
class B is A { }
class C does R { }
subset S of A where { $_ === B };

sub takes(A $x) { $x.^name }
sub refuses(&code) { my $died = False; { code(); CATCH { default { $died = True } } }; $died }

for ^3 {
    my A @a = A, B;
    is @a.elems, 2, 'type objects of a class and its subclass are stored';
    ok refuses({ my A @b = A, C }), 'an unrelated type object is refused';
}
is takes(B), 'B', 'a parameter takes a subclass type object';
ok refuses({ my $c = C; takes($c) }), 'and refuses another';
{
    my R @r = C, C;
    is @r.elems, 2, 'a role constraint takes the type object of a class doing it';
    ok refuses({ my R @q = C, A }), 'and refuses one that does not';
}
{
    my A:D $d = A.new;
    ok refuses({ $d = B }), ':D refuses a type object';
    my A:U $u = A;
    $u = B;
    ok $u === B, ':U takes it';
    ok refuses({ $u = B.new }), 'and refuses an instance';
}
ok B ~~ S, 'a subset runs its where clause on a type object';
nok A ~~ S, 'for each type object';
{
    my class A { }
    ok refuses({ my $c = A; takes($c) }), 'a lexical class of the same name is another type';
}
sub cap(::T $x, $y) { my T $z = $y; $z.^name }
is cap(B, B), 'B', 'a type capture names the first type';
is cap(C, C), 'C', 'and another type in the next call';
ok refuses({ cap(C, B) }), 'and checks against that one';
