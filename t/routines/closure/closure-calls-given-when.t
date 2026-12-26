use Test;

# Closures held in variables whose body is a `given`.

plan 14;

{
    my &pick = -> $x { given $x { when 1 { 'one' }; when Str { "s$_" }; default { 'other' } } };
    is (1, 'a', 2, 1).map({ pick($_) }).join(','), 'one,sa,other,one', 'when and default';
    my &val = -> $x { do given $x { when 1 { 2 } } };
    is (val(1), val(1)).join(','), '2,2', 'do given';
    nok val(3), 'with no match';
    my &topic = -> $x { given $x { $_ + 1 } };
    is (topic(1), topic(2)).join(','), '2,3', 'the topic in an expression';
    my &after = -> $x { my $r = 0; given $x { when 1 { $r = 5 }; default { $r = 6 } }; $r + $x };
    is (after(1), after(2), after(1)).join(','), '6,8,6', 'a statement after it';
    my &nested = -> $x, $y { given $x { when 1 { given $y { when 2 { 'b' }; default { 'c' } } }; default { 'd' } } };
    is (nested(1, 2), nested(1, 3), nested(0, 2)).join(','), 'b,c,d', 'nested';
}

{
    my &pick = -> $x { given $x { when 1 { 'one' }; default { 'other' } } };
    $_ = 'mine';
    pick(1) for ^3;
    is $_, 'mine', "the caller's topic is unchanged";
    my @seen;
    for 5, 6 { pick(1); @seen.push($_) }
    is @seen.join(','), '5,6', "so is a loop's";
    my $r = do given 7 { my $p = pick(2); "$p$_" };
    is $r, 'other7', "and a given's";
    my @out;
    given 1 { when 1 { @out.push(pick(1)); @out.push('after') } };
    is @out.join(','), 'one,after', 'a match inside ends the inner given only';
}

{
    class Even { method ACCEPTS($n) { $n %% 2 } }
    my &even = -> $x { given $x { when Even { 'even' }; default { 'odd' } } };
    is (1, 2, 3, 4).map({ even($_) }).join(','), 'odd,even,odd,even', 'an ACCEPTS of its own';
    my &bool = -> $x { given $x { when $_ > 2 { 'big' }; default { 'small' } } };
    is (1, 3).map({ bool($_) }).join(','), 'small,big', 'a condition';
    my &copy = -> $x is copy { given $x { when 1 { $x = 5 } }; $x };
    is (copy(1), copy(2), copy(1)).join(','), '5,2,5', 'a store to the parameter';
    is (1, 2).map(-> $x { given $x { when 1 { 'a' }; default { 'b' } } }).join(','), 'a,b', '.map';
}
