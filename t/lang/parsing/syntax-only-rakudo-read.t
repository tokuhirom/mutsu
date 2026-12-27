use Test;

# Syntax rakudo reads and mutsu refused, or could not get through (#24891).

plan 60;

# A word that starts a statement is a label, or a routine's name in a term.
{
    my @seen;
    default: @seen.push: 1;
    if: @seen.push: 2;
    POST: @seen.push: 3;
    do: @seen.push: 4;
    is @seen, [1, 2, 3, 4], 'a keyword is a label in front of ": "';
    loop: for 1, 2 { @seen.push: 5; last loop }
    is @seen.tail(2), (4, 5), 'and a loop can be left by it';
}
for <default if when> -> $word {
    throws-like "my \$x = $word;", X::Undeclared::Symbols,
        "`$word` in a term is an undeclared routine";
}
throws-like 'my $x = POST;', X::Comp, 'a phaser without its block is refused';

# Blocks and statements.
{
    my @seen;
    (repeat -> $x { @seen.push: 'once' } while 0);
    is @seen, ['once'], 'a pointy block of a `repeat` in brackets';

    sub nothing-taken { take-rw if 0 }
    is-deeply (gather nothing-taken).List, (), '`take-rw if` without an operand';
    sub taken-without { take-rw if 1 }
    throws-like { eager gather taken-without }, Exception, 'which dies where it runs',
        message => /'take-rw without parameters'/;
    my $a = 1;
    ($_)++ for gather { take-rw $a if 1 };
    is $a, 2, '`take-rw` with an operand still takes the container';
}

# The representation of a grammar.
{
    my grammar Plain is repr('P6opaque') { token TOP { a+ } }
    is Plain.parse('aa').Str, 'aa', 'a grammar with a representation parses';
    is Plain.REPR, 'P6opaque', 'and has it';
}

# Versions that leave the point release open.
for 'v6.e.*' => v6.e, 'v6.d.2+' => v6.e, 'v6.d.*' => v6.d, 'v6.c.*' => v6.c, 'v6.c+' => v6.e {
    is-deeply run-version(.key), .value.Str, "`use {.key}`";
}
for <v6.d.2 v6.d.x v6.x v6.d.2.3 v6.foo.*> -> $version {
    is-deeply run-version($version), 'refused', "`use $version` is refused";
}
sub run-version($version) {
    my $proc = run $*EXECUTABLE, '-e', "use $version; print \$*RAKU.version", :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    $proc.exitcode == 0 ?? $out !! 'refused'
}

# A number that starts with its dot is an argument.
{
    sub sum-of(*@numbers) { @numbers.sum }
    my $x = sum-of .5, .25;
    is $x, .75, 'a listop takes numbers that start with a dot';
    throws-like 'my $y = 1 .5', X::Comp, 'a number does not';
    throws-like 'no-such-routine .5', X::Undeclared::Symbols,
        'an undeclared routine is reported as one';
}

# `$.name` in a string.
{
    my class Strings {
        has $.θ = 1;
        has $.a = 2;
        has $.don't = 3;
        has @.é = 4, 5;
        method ö { 6 }
        method greek { "$.θ" }
        method called { qq|$.ö()| }
        method elements { "$.é[1] @.é[]" }
        method dashes { "$.a- $.a--b $.a-1" }
        method quote { "$.don't" }
    }
    is Strings.new.greek, '1', 'an attribute with a letter that is not ASCII';
    is Strings.new.called, '6', 'and a method';
    is Strings.new.elements, '5 4 5', 'and an array';
    is Strings.new.dashes, '2- 2--b 2-1', 'a dash that no letter follows is text';
    is Strings.new.quote, '3', 'an apostrophe in front of a letter is of the name';
}

# `S[...] op= value`.
{
    $_ = 'a5b7';
    is S[\d] += 3, 'a8b7', '`S[] +=`';
    is S{\d} ~= 'x', 'a5xb7', '`S{} ~=`';
    is (S:g[\d] x= 2), 'a55b77', '`S:g[] x=`';
    is $_, 'a5b7', 'the topic keeps its value';
    ss[a\d] ~= 'x';
    is $_, 'a5xb7', '`ss[] ~=` changes it';
}

# The default of a parameter that is a sub-signature.
{
    sub typed(Array ($y, $z) = [1, 2]) { $y + $z }
    is typed(), 3, 'the default of a typed sub-signature';
    is typed([3, 4]), 7, 'an argument instead';
    is &typed.count, 1, 'it takes one argument';
    is &typed.arity, 0, 'and needs none';
    sub untyped(($y) = [5]) { $y }
    is untyped(), 5, 'the default of an untyped sub-signature';
    is untyped([6]), 6, 'an argument instead';
    sub second($x, ($y) = [$x + 1]) { $x * $y }
    is second(3), 12, 'a default that reads the parameter before it';
    is (-> Array ($a) = [4] { $a })(), 4, 'of a pointy block';
    is :(Int ($y, $z) = 1).raku, ':(Int $ ($y, $z) = 1)', 'the signature shows it';
}

# An unspace that ends a closure in a string.
is "{ 1 \ }", '1', 'an unspace at the end of a closure in a string';
is "a{ 'b' \  }c{ 2 }", 'abc2', 'more white space, and another closure';

# Heredocs that a closure of a substitution or a regex starts.
{
    $_ = 'a';
    s/a/{q:to/E/}/;
      x
      E
    is $_, "x\n", 'a heredoc in a replacement';
    $_ = 'a';
    s/a/{q:to/E/}{q:to/F/}/;
      x
      E
      y$_
      F
    is $_, "x\ny\$_\n", 'two of them';
    is $?LINE, 137, 'the lines after them count on';
    $_ = 'a';
    my $new = S/a/{q:to/E/}/;
      x
      E
    is $new, "x\n", 'of `S///`';
}

# Operators without a symbol: variables, but no operators.
{
    no worries;
    my &infix:<> = { 5 };
    my &postfix:<> = { 6 };
    my &prefix:<> = { 7 };
    is &infix:<>.(), 5, '`&infix:<>` is a variable';
    is &postfix:<>.(), 6, '`&postfix:<>` too';
    is &prefix:<>.(), 7, '`&prefix:<>` too';
    is -1 + 2, 1, 'and no operator';
}

# Refused, where mutsu crashed.
{
    for '5 [[]] 3', '5 [[[]]] 3', '5 [[ ]] 3' -> $code {
        throws-like $code, X::Syntax::Missing, "`$code`", what => 'infix inside []';
    }
    is (5 [[+]] 3), 8, 'nested brackets around an infix';
    for q[sub f() is DEPRECATED(') { }], q[sub f() is DEPRECATED(") { }] -> $code {
        throws-like $code, X::Comp, "`$code`",
            message => /'Unable to parse expression in ' [single || double] ' quotes'/;
    }
}
