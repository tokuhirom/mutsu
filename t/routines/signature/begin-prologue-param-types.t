use Test;

plan 10;

# A nested BEGIN the loader keeps in the BEGIN-time prologue (here: the
# `keep` routine's symbolic EVAL lookup holds every later nested BEGIN of
# the unit there) sees a parameter as its declared type does at BEGIN time,
# as a parse-time one does (#20808). The values are rakudo's.

my ($typed, $code, $code-d, $array, $hash, $named, $mu, $coerce, $class, $obj);

sub keep { BEGIN { $typed = 1 if EVAL q[1] eq "never" } }

sub typed(Int $p) { BEGIN $typed = $p.raku; $p }
is $typed ~ ' ' ~ typed(2), 'Int 2', 'a typed parameter holds its type object';

sub code(Int &cb) { BEGIN $code = &cb.raku; cb() }
is $code ~ ' ' ~ code(-> --> Int { 42 }), 'Callable[Int] 42',
    'a typed code parameter holds the parameterized Callable';

sub code-d(Str:D &cb) { BEGIN $code-d = &cb.raku; 1 }
is $code-d, 'Callable[Str:D]', 'a code parameter keeps its type smiley';

sub array(Int @a) { BEGIN $array = @a.raku; @a.elems }
is $array, 'Array[Int].new()', 'a typed array parameter holds an empty typed array';

sub hash(Int %h) { BEGIN $hash = %h.raku; %h.elems }
is $hash, '(my Int %)', 'a typed hash parameter holds an empty typed hash';

sub named(Str :$n) { BEGIN $named = $n.raku; $n }
is $named, 'Str', 'a typed named parameter holds its type object';

sub definite(Int:D $q) { BEGIN $mu = $q.raku; $q }
is $mu, 'Int', 'a definite parameter holds its type object';

sub coerce(Int(Str) $p) { BEGIN $coerce = $p.raku; $p }
is $coerce, 'Int', 'a coercion parameter holds its target type object';

{
    my class L { }
    sub local(L $l) { BEGIN $class = $l.raku; $l }
    is $class, 'L', 'a parameter typed with a class of an inner scope';
}

# The BEGIN that copies the parameter's value out (not its `.raku`) stores
# the `Callable[Str:D]` type object into the typed code variable.
sub code-obj(Str:D &cb) { BEGIN $obj = &cb; 1 }
is $obj.raku, 'Callable[Str:D]', 'the parameterized Callable type object itself';
