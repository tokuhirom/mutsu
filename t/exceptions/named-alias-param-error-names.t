use Test;

# An aliased named parameter (`:degree(:$d)`) is named in binding errors as
# rakudo names it (#22952):
# - a type or constraint failure names the variable it binds (`$d`), or
#   `<anon>` for `:d($)`;
# - a missing required named parameter is reported by rakudo's fast binder as
#   "Required named parameter '<first name>'", but a signature that has a
#   parameter answering three or more names (`:a(:b(:$x))`) binds on rakudo's
#   slow path, which reports "Required named argument '<variable>'".

plan 12;

sub msg(&code) {
    code();
    CATCH { default { return .message.lines[0] } }
    'no exception';
}

sub two(UInt:D :degree(:$d)!, Numeric:D :arg(:argument(:$x))!) { }

is msg({ two(|%(x => 1)) }), "Required named argument 'd' not passed",
    'missing named in a slow-binder signature names the variable';
is msg({ two(:d(-1), :x(1)) }),
    "Constraint type check failed in binding to parameter '\$d'; expected UInt but got Int (-1)",
    'a subset failure names the alias leaf';
is msg({ two(:d(1), :x("a")) }),
    "Type check failed in binding to parameter '\$x'; expected Numeric but got Str (\"a\")",
    'a type failure names the alias leaf (two-level alias)';

sub one(:degree(:$d)!, :$z) { }
is msg({ one(:z) }), "Required named parameter 'degree' not passed",
    'missing named in a fast-binder signature names the first key';

sub arr(:d(:@x)!, :a(:b(:$y))) { }
is msg({ arr(:y) }), "Required named argument 'x' not passed",
    'slow-binder message drops the sigil of an array leaf';

sub anon(:d($)!, :a(:b(:$y))) { }
is msg({ anon(:y) }), "Required named argument 'd' not passed",
    'slow-binder message names the key when the leaf is anonymous';

sub anon-typed(Int :d($)) { }
is msg({ anon-typed(:d("x")) }),
    "Type check failed in binding to parameter '<anon>'; expected Int but got Str (\"x\")",
    'an anonymous alias leaf is <anon>';

sub typed(Int :degree(:$d)) { }
is msg({ typed(:d("x")) }),
    "Type check failed in binding to parameter '\$d'; expected Int but got Str (\"x\")",
    'a one-level alias names its variable in a type failure';

sub where-alias(:degree(:$d)! where * > 0) { }
is msg({ where-alias(:d(-1)) }),
    "Constraint type check failed in binding to parameter '\$d'; expected anonymous constraint to be met but got Int (-1)",
    'a where failure names the alias leaf';

class C {
    method m(UInt :degree(:$d)) { }
    method n(:a(:b(:$x))!) { }
}
is msg({ C.m(:d(-1)) }),
    "Constraint type check failed in binding to parameter '\$d'; expected UInt but got Int (-1)",
    'a method names the alias leaf too';
is msg({ C.n() }), "Required named argument 'x' not passed",
    'a method with a three-name parameter uses the slow-binder message';

sub plain(:$d!) { }
is msg({ plain(|%()) }), "Required named parameter 'd' not passed",
    'an unaliased named parameter keeps its message';
