use v6;
use Test;

# Differences that rakudo's own tests (t/02-rakudo) found, tenth part (#25107).

plan 52;

# A routine declaration at the end of a routine is its answer.
{
    class Declarer {
        method a-method { my method named { "my-" ~ self.^name } }
        method a-sub { my sub named { 5 } }
        method a-regex { my regex named { a } }
    }
    is Declarer.a-method.name, 'named', 'a method answers the method it declares';
    is Declarer.a-sub.name, 'named', 'and the sub';
    is Declarer.a-regex.^name, 'Regex', 'and the regex';
    role Maker { method make { my method named { "my-" ~ self.^name } } }
    class Taker { }
    Taker.^add_method('borrowed', Maker.make);
    is Taker.new.borrowed, 'my-Taker', 'a method of a role adds its own method to a class';
    sub declares { my method g { 5 } }
    is declares().name, 'g', 'a sub answers a method too';
}

# `R,` joins a list, so the call before it takes no invocant.
is (comb sum 1000 R, 2000: 2).join('|'), '30|00', 'a listop before `R,` takes the whole list';
is (comb sum 1000, 2000: 2).join('|'), '30|00', 'as before a plain comma';

# The parameter of a pointy block with a sigil checks what it is given.
sub refused(&code, $sigil-role, $name) {
    my $error;
    { code(); CATCH { default { $error = $_ } } }
    subtest "$name takes $sigil-role only" => {
        plan 2;
        isa-ok $error, X::TypeCheck::Binding::Parameter;
        like $error.message, /^ "Type check failed in binding to parameter '$name'; expected $sigil-role but got "/;
    }
}
refused { given 5 -> @row { } }, 'Positional', '@row';
refused { if 5 -> @list { } }, 'Positional', '@list';
refused { if 5 -> %map { } }, 'Associative', '%map';
refused { with 5 -> @given { } }, 'Positional', '@given';
refused { given 5 -> &code { } }, 'Callable', '&code';
refused { given Nil -> @none { } }, 'Positional', '@none';
given (1, 2).Seq -> @r { is @r.raku, '(1, 2)', 'a Seq is a list there' }
given [1, 2] -> @r { @r.push(3); is @r.elems, 3, 'an array is taken as it is' }
given { a => 1 } -> %h { is %h<a>, 1, 'and so is a hash' }
given (a => 1) -> %h { is %h.^name, 'Pair', 'and a pair' }

# A store through an undefined variable of a subset type.
{
    subset Ints of Array[Int];
    my Ints $t;
    $t[0] = 42;
    is $t.^name, 'Array[Int]', 'a subset of Array[Int] makes an Array[Int]';
    my Ints $u;
    dies-ok { $u[0] = "x" }, 'whose elements are checked';
    subset Counts of Hash[Int];
    my Counts $h;
    $h<a> = 42;
    is $h.^name, 'Hash[Int]', 'a subset of Hash[Int] makes a Hash[Int]';
    subset Fixed of List;
    my Fixed $l;
    throws-like { $l[0] = 42 }, X::Parameter::InvalidConcreteness, 'a List has no place to store';
}

# The type object Hash::Ordered.
{
    my Hash::Ordered $h;
    is ($h.keys, $h.values, $h.pairs, $h.kv, $h.antipairs)».elems.join, '00000', 'an undefined one is empty';
    is $h.raku, 'Hash::Ordered', 'and shows as its type';
    is $h.map({ 1 }).elems, 1, 'and is one item to map';
    $h<b> = 1;
    $h<a> = 2;
    is $h.^name, 'Hash::Ordered', 'a store makes a Hash::Ordered';
    is $h.keys.join('|'), 'b|a', 'which keeps the order';
}

# The key type of a hash is known at compile time.
{
    sub shape-refused($code) {
        throws-like $code, X::Comp::AdHoc, message => /'Invalid hash shape; type expected'/, $code;
    }
    shape-refused 'sub f(\t) { my %h{t} }';
    shape-refused 'my \t = Int; my %h{t}';
    shape-refused '-> \t { my %h{t} }';
    shape-refused 'my $c = Int; constant K = $c; my %h{K}';
    is EVAL('constant K = Int; my %h{K}; %h.^name'), 'Hash[Any,Int]', 'a constant type is one';
    is EVAL('sub f(::T) { my %h{T}; %h.^name }; f(Int)'), 'Hash[Any,Int]', 'and so is a captured type';
}

# Hash.^parameterize takes a default value, which is no part of the type.
is Hash.^parameterize(Int(), Str, Int).^name, 'Hash[Int(Any),Str]', 'a default is left out of the name';
is Hash.^parameterize(Int, Str(Any), Int).^name, 'Hash[Int]', 'and so is the key type of a plain hash';
ok Hash.^parameterize(Int(), Str, Int) =:= Hash[Int(), Str], 'it is the same type';

# A core routine is a value to repeat.
{
    constant F = &uc;
    is ((0 || F) xx 2).elems, 2, 'xx does not call a routine it repeats';
    is (F xx *)[1].name, 'uc', 'an endless repetition neither';
    constant B = { 5 };
    is (B xx *)[1].^name, 'Block', 'nor a block';
}

# `.trans` with a closure leaves the last match in `$/`.
{
    "old" ~~ /(old)/;
    is "a1c2".trans(/(\d)/ => { "<$0>" }), 'a<1>c<2>', 'the closure sees the match';
    is ~$/, '2', 'which stays in $/';
    "old" ~~ /(old)/;
    is "abc".trans("b" => { "<$/>" }), 'a<b>c', 'the closure of a string sees it';
    is $/, 'b', 'which stays as well';
    "old" ~~ /(old)/;
    is "abc".trans("b" => "x"), 'axc', 'a string for a string';
    is ~$/, 'old', 'leaves $/ alone';
}

# `is onearg` in a declared list says nothing.
{
    my ($a is onearg);
    $a = 3;
    is $a, 3, 'a variable of a list may be `is onearg`';
}

# A literal beside a native parameter picks the native candidate.
{
    multi ranked(int $a, int $b) { 'int' }
    multi ranked(int $a, Int $b) { 'Int' }
    sub via(int $p) { ranked($p, 1) }
    is via(3), 'int', 'in the last statement of a routine';
    sub local($p) { my int $q = 3; ranked($q, 1) }
    is local(3), 'int', 'for a native variable';
}

# The next candidate of a method called on the type object is the core method.
{
    class KeysOfHash is Hash { method keys { nextsame } }
    is KeysOfHash.keys.elems, 0, 'the keys of an undefined Hash';
    class ElemsOfArray is Array { method elems { callsame } }
    is ElemsOfArray.elems, 1, 'the elems of an undefined Array';
    class MadeByInt is Int { method new(|) { callsame } }
    is MadeByInt.new(3), 3, 'a constructor reaches the constructor';
}
{
    my $answer = do given 5 -> $x { };
    nok $answer.defined, 'an empty block with a parameter answers Nil';
    $answer = do given [5] -> @x { };
    nok $answer.defined, 'also for an array parameter';
}
