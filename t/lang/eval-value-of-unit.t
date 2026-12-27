use Test;

# The value of an `EVAL` is the value of its own text: code that ends in a loop
# has none, and a `when` of the text leaves the text, not the block around it.

plan 28;

for 8 {
    is-deeply EVAL('for 1 { }'), Nil, 'a `for` at the end';
    is-deeply EVAL('while 0 { }'), Nil, 'a `while` at the end';
    is-deeply EVAL('loop { last }'), Nil, 'a `loop` at the end';
    is-deeply EVAL('repeat { } while 0'), Nil, 'a `repeat` at the end';
    is-deeply EVAL('my $y = 3; for 1 { }'), Nil, 'a loop after a declaration';
    is-deeply EVAL('use Test;'), Nil, 'a `use` alone';
    is $_, 8, 'the topic is untouched';
}

sub from-loop { for 8 { return EVAL 'for 1 { }' } }
is-deeply from-loop(), Nil, 'returned from a routine';

{
    $_ = 8;
    is-deeply EVAL('$_ = 3; for 1 { }'), Nil, 'the topic the text sets is not its value';
    is $_, 3, '... and stays set';
}

my @seen;
given 8 {
    @seen.push: EVAL 'when 8 { "a" }; "b"';
    @seen.push: 'after';
}
is-deeply @seen, ['a', 'after'], 'a `when` leaves the text with its value';

is-deeply (1, 8, 2).map({ EVAL 'when 8 { "e" }; "o"' }).List, <o e o>, 'in a `map`';

@seen = ();
for 1, 8, 2 { @seen.push: EVAL 'when 8 { "e" }; "o"' }
is-deeply @seen, [<o e o>], 'in a `for`';

@seen = ();
given 8 { @seen.push: EVAL 'default { "d" }'; @seen.push: 'after' }
is-deeply @seen, ['d', 'after'], 'a `default`';

@seen = ();
given 8 { @seen.push: EVAL 'when 8 { succeed 3 }; 5'; @seen.push: 'after' }
is-deeply @seen, [3, 'after'], 'a `succeed` in the clause';

@seen = ();
given 8 { @seen.push: EVAL 'when 8 { proceed }; 5'; @seen.push: 'after' }
is-deeply @seen, [5, 'after'], 'a `proceed` in the clause';

@seen = ();
given 8 {
    when 8 { @seen.push: EVAL 'when 8 { 3 }'; @seen.push: 'in' }
    @seen.push: 'no';
}
is-deeply @seen, [3, 'in'], 'inside another clause';

is EVAL('$_ = 8; when 8 { 1 }; 5'), 1, 'with no topicalizer around it';

given 8 {
    throws-like { EVAL 'succeed 3; 5' }, X::ControlFlow, 'a `succeed` with no clause';
}

sub worries(Str $text) {
    my $proc = run $*EXECUTABLE, '-e', "given 8 \{ EVAL '$text' }", :out, :err;
    $proc.err.slurp(:close).comb('Useless use')
}
is worries('when 8 { 1 }; 5').elems, 0, 'the last value of the clause is not sunk';
is worries('when 8 { 1; 2 }; 5').elems, 1, '... what is before it is';

{
    my $x;
    $_ = 'ab';
    nok $_ ~~ / a <?{ $x = 0 }> /, 'an assertion takes the value it assigns: false';
    ok $_ ~~ / a <?{ $x = 1 }> /, '... and true';
}

{
    my $t = '';
    sub in-order(:$a where { $t ~= 'a' }, :$b where { $t ~= 'b' }) { $t }
    is in-order(b => 1, a => 2), 'ab', 'a `where` that ends in an assignment';
    my @seen;
    sub collects($x where { @seen = $x, 1 }) { @seen.elems }
    is collects(5), 2, '... to an array';
    my $n;
    sub refused($x where { $n = 0 }) { 1 }
    dies-ok { refused(5) }, '... goes by the assigned value';
    is $n, 0, '... which is stored';
    subset Never of Int where { $n = 0 };
    nok 5 ~~ Never, '... and so does a subset';
}
