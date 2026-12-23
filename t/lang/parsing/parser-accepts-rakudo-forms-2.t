use Test;

# Forms rakudo accepts that mutsu refused or read as something else (#23182).

plan 73;

# A heredoc started inside an interpolated closure.
is "<{q:to/E/}>", "<a\n>", 'heredoc in a closure of a double-quoted string';
a
E
is "x{q:to/E/.uc}y" ~ 2, "xB\ny2", 'a method call follows the heredoc';
b
E
is qq[<{q:to/E/}>], "<c\n>", 'heredoc in a closure of qq[]';
c
E
is "{q:to/E/ ~ q:to/F/}", "d\ne\n", 'two heredocs in one closure';
d
E
e
F

# Braces inside a quote of a closure.
is qq[{ '}' }], '}', 'a closing brace quoted in a closure of qq[]';
is q:c[{ '}' }], '}', 'and of q:c[]';
is qq[a{ "b" }c], 'abc', 'a quote without a brace';
is ~("x}y" ~~ /"{ '}' }"/), '}', 'and of a quoted regex atom';

# Declarations as terms.
{
    my ($x, $y) if 1;
    ok !$x.defined && !$y.defined, 'my (...) if COND declares the list';
}
{
    enum <pa pb> if 1;
    is pb.value, 1, 'an anonymous enum with a modifier';
}
{
    enum <pc pd> if 0;
    is pd.value, 1, 'a false condition does not undo it';
}
{
    class WithFor { method m { 5 } } for 1;
    is WithFor.m, 5, 'class D { } for LIST';
}
{
    class WithIf { method m { 6 } } if 0;
    is WithIf.m, 6, 'class D { } if 0 still declares the class';
}
{
    my class MyIf { method m { 7 } } if 0;
    is MyIf.m, 7, 'my class D { } if 0';
}
{
    subset SmallInt of Int where * < 10 if 1;
    ok 3 ~~ SmallInt, 'a subset with a modifier';
    nok 30 ~~ SmallInt, 'which keeps its constraint';
}
{
    role ARole { method r { 8 } } if 1;
    is ARole.r, 8, 'a role with a modifier';
}
{
    my $seen = 0;
    class Counted { } for ^3 .map({ $seen++; $_ });
    is $seen, 3, "the modifier's operand is evaluated";
}
{
    class Compared { } === 1;
    is Compared.^name, 'Compared', 'an infix after a class declaration';
    my class MyCompared { } === 1;
    is MyCompared.^name, 'MyCompared', 'and after a my class';
}

# A method call after a number that cannot take a decimal point.
is 1.5. abs, 1.5, '1.5. abs';
is ½. abs, 0.5, '½. abs';
throws-like '2. abs', X::Syntax::Number::IllegalDecimal, '2. abs is still an error';
throws-like { ½.=abs }, X::Assignment::RO, '½.=abs compiles, and assigns to a Rat';

# Set operator assignment after a declaration.
{
    my @z (|)= 1;
    is-deeply @z.sort.List, (1 => True,), 'my @z (|)= 1';
    my %h (+)= 1;
    is %h<1>, 1, 'my %h (+)= 1';
}

# Literal parameters with a constraint or a default.
{
    sub lit-where(1 where 1) { 8 }
    is lit-where(1), 8, 'sub f(1 where 1)';
    sub lit-never(1 where 2) { 8 }
    dies-ok { lit-never(1) }, 'the constraint is checked';
    sub lit-default(1 = 1) { 9 }
    is lit-default(), 9, 'sub f(1 = 1) without the argument';
    is lit-default(1), 9, 'and with it';
    dies-ok { lit-default(2) }, 'another value is refused';
}

# The default of a coercing parameter is checked when it binds.
{
    sub coerced(Int:D(Str) $x = "5") { $x }
    is-deeply coerced(), 5, 'the default is coerced';
    sub late(Int:D(Str) $x = -> { 1 }) { 8 }
    is late("3"), 8, 'an unusable default is no compile-time error';
    dies-ok { late() }, 'but fails when it is used';
}

# A typed single-argument slurpy.
is (-> Int() +x { x })("a", 4), 2, 'Int() +x coerces the list';
is (-> Str() +x { x })("a", 4), 'a 4', 'Str() +x';
is-deeply (-> Int +x { x })("a", 4).List, ("a", 4), 'Int +x constrains nothing';
{
    sub typed-one-arg(Int() +x) { x }
    is typed-one-arg("3", 4), 2, 'in a sub';
}

# Regexes.
is ~("12,,3" ~~ /^ \d+ % ',' * $/), '12,,3', 'a quantifier after a separator, with a space';
is ~("a,,a,a" ~~ /^ a+ % "," * $/), 'a,,a,a', 'and after a double-quoted one';
{
    my $m = "aaaa" ~~ / $<x>=a ** 2? /;
    is ~$m, 'aa', 'a quantified capture of a counted atom';
    is ~$m<x>, 'aa', 'has its capture';
}
is ~("[bb]" ~~ / '[' ~ ']' b* /), '[bb]', 'a goal and a quantified expression';
nok "ab,b,ba" ~~ / a ~ b* % "," a /, 'a quantified goal';
{
    class RxAttr {
        has $.x = "b";
        has @.y = <c b>;
        method item  { "abc" ~~ / $.x / }
        method inner { "abc" ~~ / a$.x c / }
        method list  { "abc" ~~ / @.y / }
        method code  { "abc" ~~ / <$.x> / }
    }
    is ~RxAttr.new.item, 'b', 'an attribute accessor in a regex';
    is ~RxAttr.new.inner, 'abc', 'between other atoms';
    is ~RxAttr.new.list, 'b', 'an array accessor';
    is ~RxAttr.new.code, 'b', '<$.x>';
}
is-deeply <a b>.map({ so "xay" ~~ / <$^w>y / }).List, (True, False), '<$^w>';
is-deeply (<a b>,).map({ ~("xay" ~~ / x @^w y /) }).List, ('xay',), '@^w';
is-deeply (<a b>,).map({ ~("xay" ~~ / <@^w> /) }).List, ('a',), '<@^w>';
{
    grammar RxGrammar { method x { "q" }; token TOP { $.x } }
    is ~RxGrammar.parse("q"), 'q', "a grammar method's value in a token";
}

{
    class RxCall {
        has $.x = "b";
        has $.x-y = "c";
        method arg($a)  { $a }
        method quant    { "abbc" ~~ / $.x+ / }
        method called   { "abc" ~~ / $.arg("b") / }
        method empty    { "abc" ~~ / a $.x() / }
        method kebab    { "abc" ~~ / $.x-y / }
        method alt      { "abc".comb(/ $.x | c /) }
        method subst    { "abc".subst(/ $.x /, "X") }
        method object   { my $r = rx/ $.x /; "abc" ~~ $r }
        method text     { "a.x" ~~ / 'a.' x / }
    }
    my $o = RxCall.new;
    is ~$o.quant, 'bb', 'a quantified accessor';
    is ~$o.called, 'b', 'an accessor call with an argument';
    is ~$o.empty, 'ab', 'an accessor call with no argument';
    is ~$o.kebab, 'c', 'a hyphenated accessor name';
    is $o.alt.join('|'), 'b|c', 'in an alternation';
    is $o.subst, 'aXc', 'in .subst';
    is ~$o.object, 'b', 'in a regex object';
    is ~$o.text, 'a.x', 'a quoted dot stays text';
}
{
    grammar RxSub {
        method x { "b" }
        token TOP { a <r> c $(self.x) }
        token r { $.x+ }
    }
    is ~RxSub.parse("abbcb"), 'abbcb', 'self in $( ) and $.x in a subrule';
}

# Assigning to what a parenthesized binding bound.
{
    my @b;
    (my $c := @b) = 1, 2;
    is-deeply @b, [1, 2], '(my $c := @b) = LIST assigns the array';
    (my @d := @b) = 3, 4;
    is-deeply @b, [3, 4], '(my @d := @b) = LIST';
    my %h;
    (my %i := %h) = a => 2;
    is-deeply %h, {a => 2}, '(my %i := %h) = PAIR';
    my $s = 1;
    (my $t := $s) += 5;
    is $s, 6, '(my $t := $s) += 5';
}

# import with arguments, and a phaser as an operand.
{
    my @order;
    sub phased { POST { @order.push("post"); 1 } and @order.push("body"); 5 }
    is phased(), 5, 'POST { } and EXPR';
}

# A class under a modifier is declared whatever the modifier says; its body is
# what the modifier governs.
{
    my @ran;
    my class Skipped { @ran.push('s'); method m { 5 } } if 0;
    is Skipped.m, 5, 'a `my class` under a false `if` is declared';
    is-deeply @ran, [], 'and its body did not run';
    my class Twice { @ran.push('t'); method m { 6 } } for 1, 2;
    is Twice.m, 6, 'a `my class` under `for` is declared';
    is-deeply @ran, ['t', 't'], 'and its body ran once per item';
}

# So is a module's and a package's.
{
    my @ran;
    module SkippedModule { @ran.push('m'); our $x = 1 } if 0;
    package SkippedPackage { @ran.push('p') } unless 1;
    is-deeply @ran, [], 'a module and a package under a false modifier do not run';
    module RunModule { @ran.push('m') } for 1, 2;
    is-deeply @ran, ['m', 'm'], 'a module under `for` runs once per item';
    module NextLine { @ran.push('n') }
    if 1 { @ran.push('i') }
    is-deeply @ran, ['m', 'm', 'n', 'i'], 'a keyword on the next line starts a statement';
}
