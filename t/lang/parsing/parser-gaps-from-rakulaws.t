use Test;

# Constructs RakuLaws uses that did not parse, or parsed as something else
# (#23521). This file passes under both mutsu and raku.

plan 55;

# A sub named like a statement is called when `(` follows at once.
{
    sub with($a)    { $a }
    sub while($a)   { $a }
    sub given($a)   { $a }
    sub if($a)      { $a }
    sub loop($a)    { $a }
    my $r = '';
    if with(1)            { $r ~= 'a' }
    if 0 || !with(0)      { $r ~= 'b' }
    if while(3)           { $r ~= 'c' }
    if given(0)           { $r ~= 'x' }
    unless if(0)          { $r ~= 'd' }
    if loop(1)            { $r ~= 'e' }
    if (1)                { $r ~= 'f' }
    is $r, 'abcdef', 'subs named like statements, called in a condition';
}

# Quoted and other computed method names on the topic.
{
    my class A { method m { 'm' } }
    my $n = 'm';
    given A.new {
        is ."m"(), 'm', '."m"()';
        is .?"m"(), 'm', '.?"m"()';
        is-deeply .*"m"(), ('m',), '.*"m"()';
        is-deeply .+"$n"(), ('m',), '.+"$n"()';
        is-deeply .*"nope"(), (), '.*"nope"()';
        my $z = 1; .*"$n"();
        pass '.*"$n"() after a semicolon';
    }
    my $abs = 'abs';
    $_ = -4; .="$abs"();
    is $_, 4, '.="$name"()';
    $_ = 'a-b'; .="substr"(0, 1);
    is $_, 'a', '.="name"(argument)';
    my &m = *.abs;
    $_ = -5; .=&m;
    is $_, 5, '.=&code';
    $_ = -6; .=&m();
    is $_, 6, '.=&code()';
    $_ = 'ab'; my $r = .="uc"();
    is "$r$_", 'ABAB', 'the value of .="name"()';
    $_ = -7; .=abs;
    is $_, 7, '.=name still works';
}

# An ideograph with a numeric value is a letter.
{
    sub 一($x) { $x }
    is 一(17), 17, 'a sub named with an ideograph, called with parentheses';
    is (一 17), 17, 'and as a listop';
    sub 二 { 42 }
    is (二), 42, 'without arguments';
    is Ⅷ + 1, 9, 'a roman numeral is a literal';
    is ½ + ½, 1, 'so is a fraction';
    throws-like '三', X::Undeclared::Symbols, 'an undeclared one is an undeclared routine';
}

# Version literals.
is v1.2.1._.01.Str, '1.2.1._.01.Str', 'a version takes underscores and every word after a dot';
is-deeply (v1.2_3).parts.list, (1, 2, '_', 3), 'an underscore inside a part';
is (v1.2+).plus, True, 'a trailing +';
is-deeply v1.2+.plus, True, 'a method right after the +';
{
    sub v1_2 { 7 }
    is v1_2(), 7, 'a sub whose name looks like a version';
}

# A list assignment in an argument list takes the comma list.
{
    sub count($a) { $a.elems }
    my (@b, %h, $s);
    is count(@b = 1, 2, 3, 4), 4, 'f(@b = 1, 2, 3, 4)';
    is-deeply @b, [1, 2, 3, 4], 'the array got the list';
    is count(%h = a => 1, b => 2), 2, 'f(%h = ...)';
    is %h.elems, 2, 'the hash got the list';
    sub cap(|c) { c }
    is-deeply cap(0, @b = 1, 2), \(0, [1, 2]), 'after another argument';
    is cap($s = 1, 2, 3).elems, 3, 'a scalar takes one item';
    is $s, 1, 'which is what it got';
    is-deeply cap(@b = 1, :x(2)), \([1, :x(2)],), 'a pair is an item of the list';
    my @c; @c.push(@b = 1, 2);
    is-deeply @c, [[1, 2],], 'in a method call';
    is-deeply cap((@b = 1), 2), \([1], 2), 'parentheses end the list';
    is cap(@b = (1, 2)).elems, 1, 'a list in parentheses';
    is cap(@b = 1, 2,).elems, 1, 'a trailing comma';
}

# The block of a statement prefix is its whole operand.
{
    is (quietly { warn 'no'; 5 } + 1), 6, 'quietly { ... } + 1';
    is (quietly { 5 }.succ), 6, 'quietly { ... }.succ';
    my $x = quietly { 5 } == 5 ?? 'a' !! 'b';
    is $x, 'a', 'quietly { ... } in a condition';
    is-deeply (sink { 5 }) // 3, 3, 'sink { ... } // 3';
    is (quietly 1, 2).elems, 2, 'quietly over a comma list';
}

# Operators declared next to `**`.
{
    sub infix:<lo>($a, $b) is looser(&infix:<**>)  { $a + $b }
    sub infix:<eq2>($a, $b) is equiv(&infix:<**>)  { $a + $b }
    sub infix:<hi>($a, $b) is tighter(&infix:<**>) { $a + $b }
    is 2 ** 3 lo 1, 9, 'looser: 2 ** 3 lo 1';
    is 4 lo 2 ** 3, 12, 'looser: 4 lo 2 ** 3';
    is 2 ** 3 lo 2 ** 2, 12, 'looser on both sides';
    is 2 * 3 lo 1, 8, 'and tighter than *';
    is -2 ** 2 lo 3, -7, 'and tighter than a prefix';
    is 2 ** 3 lo 1 lo 1, 10, 'a chain of it';
    is 2 ** 3 eq2 1, 9, 'equiv';
    is 2 ** 3 hi 1, 16, 'tighter';
    is 2 ** 2 ** 3, 256, '** is still right-associative';
    is 2 ** -1, 0.5, 'and takes a prefix on its right';
}

# An apostrophe joins a word that starts like a keyword.
{
    sub last'x      { 4 }
    sub not'x($a)   { "n$a" }
    sub so'x($a)    { "s$a" }
    is last'x(), 4, "last'x";
    is not'x(3), 'n3', "not'x with parentheses";
    is (so'x 3), 's3', "so'x as a listop";
    is (not 'x'), False, 'not before a string is the operator';
}
