use Test;
plan 14;

# A `proto` takes the call before its candidates do (#26032), and a call is
# refused at compile time only when no candidate is narrower than another.

{
    proto one($) {*}
    multi one($a, :$k) { 1 }
    multi one($a, $b) { 2 }
    my $x = 1;
    is one($x), 1, 'the call the proto takes';
    throws-like { one($x, :k) }, Exception, message => /"Unexpected named argument 'k' passed"/,
        'a name the proto does not take';
    throws-like { one($x, |(2,)) }, Exception, message => /'Too many positionals passed; expected 1 argument but got 2'/,
        'more positionals than the proto takes';
    proto two($, $) {*}
    multi two($a) { 1 }
    throws-like { two(|(1,)) }, Exception, message => /'Too few positionals passed; expected 2 arguments but got 1'/,
        'fewer positionals than the proto takes';
    proto named($, :$k) {*}
    multi named($a, :$k) { $k }
    is named($x, :k(3)), 3, 'a name the proto takes';
    proto any($, *%) {*}
    multi any($a, :$k) { $k }
    is any($x, :k(4)), 4, 'any name';
    proto capture(|) {*}
    multi capture($a, :$k) { $k }
    is capture($x, :k(5)), 5, 'a capture takes all';
}

{
    my class H {
        proto method m($) {*}
        multi method m($a, :$k) { $k }
    }
    is H.m(1, :k(6)), 6, 'the proto of a method takes names';
}

{
    my $code = 'multi f(Callable $a) { 1 }; multi f(Code $a) { 2 }; ';
    is EVAL($code ~ 'try { f(1); 0 } // "refused"'), 'refused',
        'one candidate is narrower: refused at run time';
    throws-like $code ~ 'f(1)', X::Multi::NoMatch, 'the exception is the one of the dispatch';
    throws-like 'multi f(Str $a) { 1 }; multi f(Pair $a) { 2 }; f(1)', X::TypeCheck::Argument,
        'unrelated candidates: refused at compile time';
    throws-like 'proto f($) {*}; multi f(Str $a) { 1 }; multi f(Pair $a) { 2 }; f(1)',
        X::TypeCheck::Argument, '... beside a proto as well';
    is EVAL('multi f(Str $a) { 1 }; multi f(Str $a, $b?) { 2 }; f("a")'), 1, 'a call that fits';
    is EVAL('multi f(Callable $a) { 1 }; multi f(Code $a) { 2 }; f({;})'), 2, 'the narrower one';
}
