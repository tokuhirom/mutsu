use Test;

# The signatures an error message lists are written as `.signature.gist`
# writes them (#23872).

plan 9;

sub listed(&code) {
    code();
    CATCH { default { return .message.lines.tail.trim } }
}

class A { multi method f(Int $, @, %h, :$z, Int :$k!, *@r) { } }
is listed({ A.new.f("a") }), '(A $:: Int, @, %h, :$z, Int :$k!, *@r, *%_)', 'anonymous and named parameters';
class B { multi method f(Int, Str, $, $a = 3, Int $b?, |c) { } }
is listed({ B.new.f("a") }), '(B $:: Int, Str, $, $a = 3, Int $b?, |c)',
    'a default, an optional parameter, and no *%_ after a capture';
class C { multi method f(Int @a, &x, \y, Str() $b, $c where 3) { } }
is listed({ C.new.f("a") }), '(C $:: Int @a, &x, \y, Str(Any) $b, $c where { ... }, *%_)',
    'sigils, a coercion and a constraint';
class D { multi method f(D:U: Int $x is rw, Str:D $y is copy --> Int) { } }
is listed({ D.new.f("a") }), '(D:U $:: Int $x is rw, Str:D $y is copy, *%_ --> Int)',
    'an invocant, traits and a return type';

multi g(Int $, @, |c) { }
my &g1 = &g;
is listed({ g1("a") }), '(Int, @, |c)', 'a sub: anonymous parameters and a capture';
multi h(Int $x is rw, 5 --> Str) { }
my &h1 = &h;
is listed({ h1("a") }), '(Int $x is rw, 5 --> Str)', 'a sub: a trait, a literal and a return type';

sub s(Str() $x) { }
is &s.signature.gist, '(Str(Any) $x)', 'Str() is Str(Any) in a signature';
is &s.signature.params[0].type.^name, 'Str(Any)', '... and as the type of the parameter';
nok A.^find_method('f').candidates[0].signature.gist.contains('__ANON'), 'no internal name';
