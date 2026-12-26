use Test;

# Blocks with a typed `is copy` or a `where` parameter (#17497).

plan 51;

sub why(&c) { my $r = try c(); $! ?? $!.^name !! $r }

# --- typed copies
{
    my &f = -> Int $x is copy { $x += 1; $x };
    is f(3), 4, 'a typed copy is a variable of the call';
    is f(3), 4, 'and a fresh one the next time';
    my $n = 7;
    is f($n), 8, 'from a variable';
    is $n, 7, 'which keeps its value';
    is (1, 2, 3).map(&f).join(','), '2,3,4', 'in .map';
    is (1, 2, 3).map(-> Int $y is copy { $y *= 2; $y }).join(','), '2,4,6', 'inline in .map';
    is why({ f("a") }), 'X::TypeCheck::Binding::Parameter', 'the argument is checked';

    my &bad = -> Int $x is copy { $x = "s"; $x };
    is why({ bad(1) }), 'X::TypeCheck::Assignment', 'a store is checked';
    is why({ bad(1) }), 'X::TypeCheck::Assignment', 'every time';
    my &nil = -> Int $x is copy { $x = Nil; $x };
    ok nil(1) === Int, 'Nil resets to the type';
    is nil(1).^name, 'Int', 'every time';
    my &bang = -> Str $x is copy { $x ~= "!"; $x };
    is bang("a"), 'a!', 'a Str';
    is bang("b"), 'b!', 'and again';
}
{
    my $x = "outer";
    my &f = -> Int $x is copy { $x = $x + 1; $x };
    is f(1), 2, 'a caller variable of the same name';
    is $x, 'outer', 'is left alone';
    $x = "still any";
    is $x, 'still any', 'and stays untyped';
    my &g = -> $x is copy { $x = "any"; $x };
    is g(1), 'any', 'an untyped copy of the same name takes any value';
    f(1);
    is g(1), 'any', 'also after a typed one ran';
}
{
    my &f = -> Int $x is copy { my $k = { $x }; $x++; $k() };
    is f(1), 2, 'a closure sees the copy';
    my @c = (1, 2).map(-> Int $x is copy { $x += 10; -> { $x++ } });
    is @c[0](), 11, 'a returned closure keeps its copy';
    is @c[0](), 12, 'and its changes';
    is @c[1](), 12, 'apart from the other call';
}
{
    my &f = -> Int $n is copy { my $s = 0; while $n > 0 { $s += $n; $n-- }; $s };
    is f(4), 10, 'a loop that counts the copy down';
    my &g = -> Int:D $n is copy, Str $s { $n++; "$s$n" };
    is g(1, "a"), 'a2', 'with another parameter';
    is why({ g(Int, "a") }), 'X::Parameter::InvalidConcreteness', 'a smiley';
}

{
    my &f = -> Int $x is copy { $x++; $x };
    my $c := f(1);
    is $c, 2, 'the value of the block is the copy';
    ok $c.VAR.of === Int, 'in a container of its type';
    is why({ $c = "s" }), 'X::TypeCheck::Assignment', 'which checks a store';
    is (sub { my &g = -> Int $y is copy { $y++; $y }; g(5) })(), 6, 'inside a sub';
    is (1, 2).map(&f).map(* + 1).join(','), '3,4', 'through two maps';
}

# --- where
{
    my &f = -> $x where { $_ > 2 } { $x + 1 };
    is f(3), 4, 'a clause that holds';
    is why({ f(1) }), 'X::TypeCheck::Binding::Parameter', 'one that does not';
    is f(4), 5, 'holds again';
    is (3, 4).map(-> $x where * > 2 { $x * 2 }).join(','), '6,8', 'in .map';
    is why({ (3, 1).map(-> $x where * > 2 { $x * 2 }).eager }),
        'X::TypeCheck::Binding::Parameter', 'failing in .map';
    is why({ (3, 1).max(-> $x where * > 2 { $x }) }),
        'X::TypeCheck::Binding::Parameter', 'failing in .max';
}
{
    my $limit = 5;
    my &f = -> Int $x where { $_ < $limit } { $x };
    is f(4), 4, 'a clause over an outer variable';
    $limit = 3;
    is why({ f(4) }), 'X::TypeCheck::Binding::Parameter', 'which changed';
    sub other { my $limit = 100; f(50) }
    is why({ other }), 'X::TypeCheck::Binding::Parameter', "the caller's variable is not asked";
}
{
    my &f = -> $a, $b where { $b > $a } { $b - $a };
    is f(1, 5), 4, 'a clause over an earlier parameter';
    is why({ f(5, 1) }), 'X::TypeCheck::Binding::Parameter', 'that fails';
    my $a = 100;
    is f(1, 5), 4, 'not over a caller variable of its name';
}
{
    my $runs = 0;
    sub seen($v) { $runs++; $v > 1 }
    my &f = -> $x where { seen($x) } { $x };
    is f(2), 2, 'a clause that calls a sub';
    is $runs, 1, 'runs once';
    why({ f(0) });
    ok $runs > 1, 'and when it fails';
    my &d = -> $x where { die "in where" if $x > 9; True } { $x };
    is why({ d(10) }), 'X::AdHoc', 'an exception in a clause is that exception';
    is d(1), 1, 'and the next call works';
}
{
    $_ = 'topic';
    my &f = -> $x where { $_ > 2 } { "$_ $x" };
    is f(3), 'topic 3', 'the body has the outer $_';
    is $_, 'topic', 'and so has the caller';
    my &g = -> Int $x is copy where { $_ > 2 } { $x = 1; $x };
    is g(3), 1, 'a clause checks the argument, not later stores';
}
is (sub ($x where * > 1) { return $x * 2 })(3), 6, 'an anonymous sub';
