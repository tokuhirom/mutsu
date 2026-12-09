use Test;

# A private call on a type object (`self!p` inside `C.m`) takes the cached
# plain-method lane after its first dispatch (#7573). Every shape is called
# repeatedly so the cached replay is what gets checked.

plan 8;

{
    my role R {
        method !p() { ::?CLASS }
        method m() { my $x; for "a".."c" -> $ { $x = self!p }; $x }
    }
    my class C1 does R { }
    my class C2 does R { }
    C1.m for ^5;
    C2.m for ^5;
    is C2.m.gist, '(C2)', 'a role private method answers per consuming class';
    is C1.m.gist, '(C1)', '...for the first class too';
}

{
    my class D {
        has $.v = 'inst';
        method !who() { self.DEFINITE ?? "instance $!v" !! 'type object' }
        method ask() { self!who }
    }
    my @seen = (D.ask, D.new.ask) xx 3;
    is @seen.join('|'), (('type object', 'instance inst') xx 3).join('|'),
        'type-object and instance calls of one private method stay apart';
}

{
    my class E {
        method !twice($n) { $n * 2 }
        method run($n) { self!twice($n) }
    }
    is (E.run($_) for 1..4).join(','), '2,4,6,8', 'a private call with an argument';
}

{
    my class F {
        method !secret() { 'secret' }
        method open() { self!secret }
    }
    my $wrapped = 0;
    F.open for ^3;
    F.^find_private_method('secret').wrap(-> | { $wrapped++; callsame });
    is F.open, 'secret', 'a wrapped private method still answers';
    ok $wrapped > 0, 'the wrapper runs after the lane was cached';
}

{
    my class G {
        method !p() { 'g' }
        method call-it() { self!p }
    }
    is (G.call-it xx 3).join, 'ggg', 'repeat calls of a type-object private method';
    throws-like 'G!G::p', X::Method::Private::Permission, 'outside the class it is still refused';
}
