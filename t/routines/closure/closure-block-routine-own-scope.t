use Test;

# A routine of a block (or of an EVAL) keeps the variables and candidates of
# its own scope however it is called: through a closure, through `&name`, or
# from a frame that has a variable of the same name.

plan 28;

{
    my $x = 'outer';
    sub read-x() { $x }
    my @seen;
    for ('loop',) -> $x { -> { @seen.push(read-x()) }() }
    is @seen, ['outer'], 'a `for` parameter does not hide the variable a sub reads';
    for ('loop',) -> $x { @seen.push($x) }
    is @seen[1], 'loop', 'and the loop body reads the parameter';
    is $x, 'outer', 'the outer variable is as before after the loop';
    $x = 'new';
    is read-x(), 'new', 'and still writable';
}

{
    my $x = 'outer';
    my &read = { $x };
    my @seen;
    for 'a', 'b' -> $x { my &inner = { $x }; @seen.push(read() ~ inner()) }
    is @seen, ['outera', 'outerb'], 'closures of the loop and of the block around it';
}

{
    multi sub pick(@s where { .elems > 1 }) is rw { 'many' }
    multi sub pick(@s where { .elems == 1 }) is rw { 'one' }
    my &g = &pick;
    my @three = 1, 2, 3;
    my @one = 1,;
    is g(@three), 'many', 'a `where` of an `is rw` candidate called through a code variable';
    is g(@one), 'one', 'and of the other candidate';
}

{
    constant $c = 5;
    sub write-c { $c = 1 }
    sub same-name($c) { write-c() }
    throws-like { -> { same-name(1) }() }, Exception, message => /immutable/,
        'a constant refuses the write from a caller with a parameter of its name';
    is $c, 5, 'and keeps its value';
}

{
    my $x = 'o';
    sub write-x { $x = 42 }
    my $inner;
    { my Str $x = 'a'; -> { write-x() }(); $inner = $x }
    is $x, 42, 'a sub writes its own variable, not the typed one of the caller';
    is $inner, 'a', 'which keeps its value';

    my Int $n = 3;
    sub write-n($v) { $n = $v }
    { my Str $n = 'a'; -> { write-n(5) }() }
    is $n, 5, 'the type of the own variable is the one that is checked';
    throws-like { my Str $n = 'a'; -> { write-n('s') }() }, X::TypeCheck::Assignment,
        'also when the caller has a variable of the name that would take the value';
}

{
    my $stored = 0;
    my $proxy := Proxy.new(FETCH => method () { $stored }, STORE => method ($v) { $stored = $v });
    sub container() is rw { $proxy }
    -> { container() = 7 }();
    is $stored, 7, 'a write through an `is rw` sub that returns a captured Proxy';
}

{
    my $fetches = 0;
    my $proxy := Proxy.new(
        FETCH => method () { $fetches++; 7 },
        STORE => method ($v) { },
    );
    multi sub twice(Mu $x) { my $a = $x + 1; my $b = $x + 2; $a + $b }
    multi sub twice(Mu $x, $y) { 0 }
    -> { twice($proxy) }();
    ok $fetches <= 2, 'a candidate binds what a Proxy argument fetches, not the Proxy';
}

is EVAL(q[sub mk { 1 }; my $in = do { sub mk { 2 }; mk() }; $in ~ mk()]), '21',
    'an EVAL may declare a sub that a block of it declares again';
{
    sub mk { 1 }
    is EVAL(q[sub mk { 2 }; mk()]), 2, 'an EVAL may declare a sub of the scope around it again';
    is mk(), 1, 'and the outer one is as before';
}
{
    sub g { 'sub' }
    is EVAL(q[my &g = { 'variable' }; g()]), 'variable', 'a `my &g` of an EVAL hides the sub `g`';
}

{
    sub raw(\x) is raw { x }
    sub step($x is rw) { $x++ }
    my $n = 5;
    { ++raw($n) }();
    is $n, 6, 'a block called in place steps what a raw sub returns of its argument';
    { step($n) }();
    is $n, 7, 'and hands its variable to an `is rw` parameter';
}
{
    sub same(\a, \b) { a =:= b }
    my ($c, $d) = 1, 1;
    is EVAL(q[-> { same($c, $c) ~ same($c, $d) }()]), 'TrueFalse',
        'a sub called from a closure gets the containers of its arguments';
    is EVAL(q[sub same2(\a, \b) { a =:= b }; -> { same2($c, $c) ~ same2($c, $d) }()]),
        'TrueFalse', 'also a sub of the EVAL';
}
{
    my $s;
    my Int $i;
    sub fill(\x) { x[0] = 1 }
    sub set(\x, $v) { x = $v }
    { fill($s) }();
    is-deeply $s, $[1], 'an undefined variable handed to a `\x` parameter takes an element';
    { set($i, 3) }();
    is $i, 3, 'and a value';
    $i = Int;
    throws-like { set($i, 'a') }, X::TypeCheck::Assignment, 'of its declared type';
    my &k = { set($i, 4); $i };
    is k(), 4, 'from a stored closure too';
    throws-like { set(Int, 4) }, X::Assignment::RO, 'a type object is no variable';
}
