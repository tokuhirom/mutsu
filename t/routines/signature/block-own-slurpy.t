use Test;
use MONKEY-SEE-NO-EVAL;

# `@_` belongs to the innermost block that can take a signature, unless the code
# around has read `@_` already.
plan 58;

my @got;
sub seen(\v) { @got.push: v.raku }
sub got() { my @r = @got; @got = (); @r.join(' ') }

{
    sub a { for 1, 2 { seen @_ } }
    a();
    is got, '[1] [2]', 'for passes the element';
    sub b { for (1, 2), [3, 4] { seen @_ } }
    b();
    is got, '[1, 2] [3, 4]', 'a list element is flattened';
    sub c { given 5 { seen @_ } }
    c();
    is got, '[5]', 'given passes its topic';
    sub d { with 5 { seen @_ } }
    d();
    is got, '[5]', 'with passes the tested value';
    sub e { without Int { seen @_ } }
    e();
    is got, '[Int]', 'without passes the tested value';
    sub f { if 0 { } elsif 4 { seen @_ } }
    f();
    is got, '[4]', 'elsif passes its condition';
    sub g { if 0 { } else { seen @_ } }
    g();
    is got, '[0]', 'else passes the condition before it';
    sub h { unless 0 { seen @_ } }
    h();
    is got, '[0]', 'unless passes its written condition';
    sub i { my $n = 0; while $n++ < 2 { seen @_ } }
    i();
    is got, '[Bool::True] [Bool::True]', 'while passes the condition value';
    sub j { my $n = 0; until $n++ { seen @_ } }
    j();
    is got, '[0]', 'until passes its written condition';
    sub k { my $n = 0; repeat { seen @_ } until $n++ }
    k();
    is got, '[Any] [0]', 'the first round of repeat has no condition value';
    sub l { { seen @_ } }
    l();
    is got, '[]', 'a bare block is passed nothing';
    sub m { given 5 { when 5 { seen @_ } } }
    m();
    is got, '[]', 'nor is when';
    sub n { react { whenever Supply.from-list(1, 2) { seen @_ } } }
    n();
    is got, '[1] [2]', 'whenever passes the emitted value';
}

{
    sub a { for 1, 2 -> *@_ { seen @_ } }
    a();
    is got, '[1] [2]', 'for with a written *@_';
    sub b { given 5 -> *@_ { seen @_ } }
    b();
    is got, '[5]', 'given with a written *@_';
    sub c { my $n = 0; while $n++ < 1 -> *@_ { seen @_ } }
    c();
    is got, '[Bool::True]', 'while with a written *@_';
    sub d { my $n = 0; repeat -> *@_ { seen @_ } while $n++ < 1 }
    d();
    is got, '[Any] [Bool::True]', 'repeat with a written *@_';
    sub e { with 5 -> *@x { seen @x } }
    e();
    is got, '[5]', 'with and another slurpy';
}

{
    $_ = 9;
    for 1, 2 { seen (@_[0], $_) }
    is got, '(1, 9) (2, 9)', 'a for block with @_ leaves the topic alone';
    given 5 { seen (@_[0], $_) }
    is got, '(5, 9)', 'and so does given';
    with 5 { seen (@_[0], $_) }
    is got, '(5, 9)', 'and with';
    is $_, 9, 'the topic is still the outer one';
}

{
    sub a { for 1, 2 { for 3 { seen @_ } } }
    a();
    is got, '[3] [3]', 'the innermost block takes it';
    sub b { for 1, 2 { seen @_; for 3 { seen @_ } } }
    b();
    is got, '[1] [1] [2] [2]', 'a read before a nested block shares the outer one';
    sub c { for 1 { seen @_ }; seen @_ }
    c(8);
    is got, '[1] [8]', 'a read of the routine after the block does not';
    sub d { my $n = @_; for 1 { seen @_ } }
    d(8);
    is got, '[8]', 'a read of the routine before the block does';
    sub e(*@_) { for 1 { seen @_ } }
    e(8);
    is got, '[8]', 'so does a parameter';
    sub f { @_ = 1, 2; for 3 { seen @_ } }
    f();
    is got, '[1, 2]', 'and an assignment';
    sub g { for ^@_ { seen @_[$_] } }
    g(3, 4);
    is got, '3 4', 'the header of the loop is a read of the routine';
    sub h { say-if($_) for @_ }
    sub say-if(\x) { seen x }
    h(1, 2);
    is got, '1 2', 'a statement modifier has no block';
    sub i { seen @_ for 1, 2 }
    i(3);
    is got, '[3] [3]', 'the body of a statement modifier reads the routine\'s';
    class A { method m { for 1 { seen @_ } } }
    A.m;
    is got, '[1]', 'a block in a method takes its own';
}

{
    sub a { for 1, 2 { seen (@_, $^a) } }
    a();
    is got, '([], 1) ([], 2)', 'a placeholder takes the argument first';
    sub b { if 1 { seen (%_, @_) } }
    b();
    is got, '({}, [1])', '%_ beside @_';
    sub c { for 1 { seen (@_, %_) } }
    c();
    is got, '([1], {})', 'in for too';
    sub d { if 1 { seen %_ } }
    d();
    is got, '{}', 'an if block with %_ alone';
    sub e { for 1 { seen %_ } }
    throws-like { e() }, Exception, message => /'Too many positionals'/,
        'a for block with %_ alone takes no positional';
}

{
    sub a { for 1 { @_ } }
    is &a.arity, 0, 'the routine takes no parameter';
    is &a.count, 0, 'not even an optional one';
    is &a.signature.params.elems, 0, 'and its signature is empty';
    throws-like 'sub a { for 1 { @_ } }; a(3)', Exception, 'a call with an argument is refused';
    sub b { my &c = { @_.elems }; c(4, 5) }
    is &b.signature.params.elems, 0, 'the @_ of a closure is not the routine\'s';
    is b(), 2, 'but the closure\'s';
    my &d = { if 1 { @_ } };
    is &d.count, 1, 'nor does a block take the one of a block in it';
}

{
    sub a { my @r = do for 1, 2 { @_.sum + 1 }; @r }
    is a(), '2 3', 'the values of a do for';
    sub b { for 1 .. 3 { return @_ if @_[0] == 2 } }
    is b(), '2', 'return leaves the routine';
    sub c { L: for 1, 2 { seen @_; last L } }
    c();
    is got, '[1]', 'last leaves the loop';
    my $n = 0;
    is (while $n++ < 2 { @_.elems }), '1 1', 'the values of a while';
    $n = 0;
    is (while $n++ < 2 -> $x { $x }), 'True True', 'the values of a while with a parameter';
}

{
    { my @_ = 3; }
    my &c = { @_.elems };
    is c(4, 5), 2, 'a @_ of a closed block does not reach a later closure';
    my @r = do for 1..3 -> *@x { @x[0] }
    is @r, [1, 2, 3], 'a lone slurpy parameter takes each value of a Range';
    sub f { if 1 { %_ } }
    throws-like { f(:a) }, Exception, message => /"named argument 'a'"/,
        'nor does the routine take a named argument';
}

{
    sub a { start @_.elems }
    is await(a(1, 2)), 2, 'a start without a block reads the @_ of its routine';
    my &b = { await start $^x + $^y };
    is b(1, 2), 3, 'and its placeholders';
    my @r;
    while (1, 2) -> *@a { @r = @a; last }
    is @r, [1, 2], 'a slurpy of a while collects the values of a List';
    my $l = (1, 2);
    with $l -> *@a { @r = @a }
    is @r.elems, 1, 'a List in a variable is one value';
    with (1, 2) { @r = @_ }
    is @r, [1, 2], 'the @_ of a with too';
}
