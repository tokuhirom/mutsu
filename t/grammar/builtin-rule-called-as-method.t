use Test;

plan 15;

# The built-in rules are methods of a grammar's cursor.
{
    grammar J { token TOP { <foo> }; method foo { self.alpha } }
    is J.parse("a")<foo>, 'a', 'self.alpha';
    nok J.parse("1"), '... that does not match';
}
{
    grammar J2 { token TOP { <print> <say> }; method print { self.alpha }; token say { s } }
    is J2.parse("as")<print>, 'a', 'a method named like a built-in rule';
}
{
    grammar J3 { token TOP { <foo> }; method foo { self.digit } }
    is J3.parse("1")<foo>, '1', 'self.digit';
    nok J3.parse("a"), '... that does not match';
}
{
    grammar J4 { token TOP { <foo> }; method foo { self.ws } }
    is J4.parse("  ")<foo>, '  ', 'self.ws';
}
{
    grammar J5 { token TOP { <foo> }; method foo { self.ident } }
    is J5.parse("abc")<foo>, 'abc', 'self.ident';
}
{
    grammar J6 { token TOP { <foo> }; method foo { self.alpha.alpha } }
    is ~J6.parse("ab"), 'ab', 'one after the other';
    nok J6.parse("1b"), '... when the first does not match';
}
{
    grammar J7 { token TOP { <alpha> }; method alpha { self.digit } }
    is J7.parse("1")<alpha>, '1', 'in a method that replaces another one';
}
{
    class C { }
    throws-like { C.new.alpha }, X::Method::NotFound, 'no method of another object';
}

# A submethod is not inherited, so it does not hide the rule behind it.
{
    grammar G { token TOP { <a> }; token a { x } }
    grammar H is G { submethod a { die "sub" } }
    grammar I is H { }
    is I.parse("x")<a>, 'x', 'a submethod of a parent';
    throws-like { H.parse("x") }, X::AdHoc, message => 'sub', 'the submethod of the grammar itself';
}

# Each invocation has a dispatcher of its own, also after backtracking.
{
    grammar P { token TOP { <a>+ }; token a { \w } }
    my @seen;
    grammar Q is P { token a { \w { @seen.push: callsame().Str } } }
    is ~Q.parse("abc"), 'abc', 'a rule that redispatches in a loop';
    is-deeply @seen, [<a b c>], '... once in each call';
}
