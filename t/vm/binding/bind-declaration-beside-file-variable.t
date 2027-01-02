use Test;
use lib $?FILE.IO.parent(3).add('lib-file-scalars');

# A sub's own `my @v := ...` was checked against, or stored into, the variable
# of that name the file declares.

plan 40;

sub answer(&code) { (try code()) // $!.^name }

{
    my Str @v = 'p'; my Str %h = p => 'p'; my %u = p => 1; my &c = { 9 };
    use TypedBindNamesakes;
    is answer(&array-bind), '["x", 2]', 'array bind';
    is answer(&hash-bind), '{:a("x")}', 'hash bind';
    is answer(&array-bind-in-a-block), '["x"]', 'array bind in a block';
    is answer(&hash-bind-in-a-block), '{:b("x")}', 'hash bind in a block';
    is answer(&bind-in-a-nested-sub), '["x"]', 'bind in a nested sub';
    is answer(&files-array-after-a-loop), 'X::TypeCheck::Binding', 'files array after a loop';
    is answer(&files-hash-after-a-loop), 'X::TypeCheck::Binding', 'files hash after a loop';
    is answer(&own-type), 'Array[Str].new("x")', 'own type';
    is answer(&own-type-refuses), 'X::TypeCheck::Binding', 'own type refuses';
    is answer(&bound-again), '[5]', 'bound again';
    is answer(&declared-then-bound), '["x"]', 'declared then bound';
    is answer(&hash-declared-then-bound), '{:a("x")}', 'hash declared then bound';
    is answer(&files-array-refuses), 'X::TypeCheck::Binding', 'files array refuses';
    is answer(&files-hash-refuses), 'X::TypeCheck::Binding', 'files hash refuses';
    is answer(&block-hash), '{:o(1)}', 'block hash';
    is files(), '{:o(1)} [7, 8] 1', 'the variables of the file after it';
    is answer(&loop-hash), 'X::TypeCheck::Binding', 'loop hash';
    is files(), '{:o(1)} [7, 8] 1', 'the variables of the file after it';
    is answer(&if-hash), '{:o(1)}', 'if hash';
    is files(), '{:o(1)} [7, 8] 1', 'the variables of the file after it';
    is answer(&block-array), '[7, 8]', 'block array';
    is files(), '{:o(1)} [7, 8] 1', 'the variables of the file after it';
    is answer(&block-code), '1', 'block code';
    is files(), '{:o(1)} [7, 8] 1', 'the variables of the file after it';
    is answer(&own-hash-in-a-closure), '22', 'own hash in a closure';
    is files(), '{:o(1)} [7, 8] 1', 'the variables of the file after it';
    is "@v.raku() %h.raku() %u.raku() {c()}", 'Array[Str].new("p") (my Str % = :p("p")) {:p(1)} 9', 'the variables of the program';
}

{
    use TypedOurNamesakes;
    is answer(&array-bind), '["x", 2]', 'array bind';
    is answer(&hash-bind), '{:a("x")}', 'hash bind';
    is answer(&array-bind-in-a-block), '["x"]', 'array bind in a block';
    is answer(&hash-bind-in-a-block), '{:b("x")}', 'hash bind in a block';
    is answer(&bind-in-a-nested-sub), '["x"]', 'bind in a nested sub';
    is answer(&own-type), 'Array[Str].new("x")', 'own type';
    is answer(&own-type-refuses), 'X::TypeCheck::Binding', 'own type refuses';
    is answer(&bound-again), '[5]', 'bound again';
    is answer(&declared-then-bound), '["x"]', 'declared then bound';
    is answer(&hash-declared-then-bound), '{:a("x")}', 'hash declared then bound';
    is answer(&files-array-refuses), 'X::TypeCheck::Binding', 'files array refuses';
    is answer(&files-hash-refuses), 'X::TypeCheck::Binding', 'files hash refuses';
}

# A loop that redeclares and binds each time.
{
    use TypedBindNamesakes;
    is answer({ array-bind() for ^300; array-bind() }), '["x", 2]', 'after many calls';
}
