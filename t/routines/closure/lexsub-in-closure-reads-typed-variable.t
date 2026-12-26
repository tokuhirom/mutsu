use Test;

# A sub declared in a closure reads and writes the variables of the closure's
# run, whatever their type is, also when it is called from a block that runs
# after the closure has returned.

plan 21;

class Foo { has $.a = 5 }

my &param = -> Bool $v { my sub get { $v }; my &g = { get() }; &g };
is-deeply param(True)(), True, 'a Bool parameter';
my &object = -> Foo $v { my sub get { $v.a }; my &g = { get() }; &g };
is object(Foo.new)(), 5, 'a parameter of a class';
my &copied = -> $v is copy { my sub get { $v }; my &g = { get() }; $v++; &g };
is copied(3)(), 4, 'an untyped parameter with is copy';
my &named = -> :$v is copy { my sub get { $v }; my &g = { get() }; &g };
is named(v => 3)(), 3, 'a named one';
my &nil = -> $v { my sub get { $v }; my &g = { get() }; &g };
is-deeply nil(Nil)(), Nil, 'a parameter that is given Nil';
is-deeply nil(3)(), 3, 'and one that is not';
is-deeply (-> $v { my sub get { $v }; my $x = 0; (while ++$x <= 2 { get() }).List })(Nil),
    (Nil, Nil), 'the values of a loop';

my &real-of = -> $n {
    my Real $v = $n;
    my sub set($n) { $v = $n }
    my sub get { $v }
    my &g = { set($_) if .defined; get() }
    &g
};
my ($one, $two) = real-of(1), real-of(2);
is $one(Any), 1, 'a typed variable';
is $two(Any), 2, 'of the second run';
is $one(2.5), 2.5, 'written by a sub';
is $two(Any), 2, 'the other run keeps its own';
throws-like { $one("a") }, X::TypeCheck::Assignment, 'a value of another type is refused';
is $one(Any), 2.5, 'and changes nothing';

my &positive = -> {
    my subset Positive of Int where * > 0;
    my Positive $v = 1;
    my sub set($n) { $v = $n; $v }
    my &g = { set($_) }
    &g
};
throws-like { positive()(-3) }, X::TypeCheck::Assignment, 'so is one a subset refuses';
is positive()(8), 8, 'and one it takes is stored';

my &readonly = -> Real $v { my sub set($n) { $v = $n }; my &g = { set($_) }; &g };
dies-ok { readonly(3)(4) }, 'a parameter stays read-only';

my &later = -> { my Bool $v = True; my sub get { $v }; my &g = { get() }; $v = False; &g };
is-deeply later()(), False, 'a write of the closure is seen';
my &any = -> { my Any $v = 1; my sub get { $v }; my &g = { get() }; &g };
is any()(), 1, 'the type Any';
my &list-in = -> { my Array $v = [1]; my sub get { $v }; my &g = { get() }; $v.push(3); &g };
is-deeply list-in()(), $[1, 3], 'an Array in a scalar';
my &code-in = -> { my Callable $v = { 5 }; my sub get { $v() }; my &g = { get() }; &g };
is code-in()(), 5, 'a Callable';
my &unset = -> { my Bool $v; my sub get { $v }; my &g = { get() }; &g };
is-deeply unset()(), Bool, 'a variable without a value';
