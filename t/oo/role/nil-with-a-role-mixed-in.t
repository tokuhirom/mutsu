use Test;

# `Nil but R` is a Nil, with the methods of the role.
plan 20;

role R { method hi { 7 } }
my \n = Nil but R;

ok n ~~ Nil, 'smartmatches Nil';
ok n ~~ R, 'and the role';
nok Nil ~~ n, 'a plain Nil does not match it';
is (do given n { when Nil { 'nil' }; default { 'default' } }), 'nil', 'when Nil takes it';
is n.hi, 7, 'the method of the role';
ok n.foo === Nil, 'a method that neither has is Nil';
ok n.foo(1, :x) === Nil, 'also with arguments';
ok n."foo"() === Nil, 'also by name';
is n.elems, 1, 'a method of Any';
nok n.defined, 'it is not defined';
is n // 4, 4, 'nor for //';
is n.^name, 'Nil+{R}', 'its type name';

multi kind(Nil) { 'Nil' }
multi kind($)   { 'other' }
is kind(n), 'Nil', 'a multi candidate for Nil takes it';

{
    my $x = n;
    is $x.hi, 7, 'a variable keeps the role';
    ok $x.foo === Nil, 'and answers other methods with Nil';
}

sub implicit(--> Int) { n }
sub explicit(--> Int) { return n }
is implicit().hi, 7, 'it passes the return type of a routine';
is explicit().hi, 7, 'also with return';

role G { method gist { 'G' }; method Str { 'S' } }
is (Nil but G).gist, 'G', 'the gist of the role';
is ~(Nil but G), 'S', 'and its Str';

{
    my $five = 5 but R;
    throws-like { $five.foo = 3 }, X::Method::NotFound,
        'assignment to a method that a value with a role does not have';
}
