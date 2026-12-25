use Test;

# A `.=` in the place of a term is the topic's method call only with the name
# right after it; and what a call with too many arguments dies with (#24063).
# This file passes under both mutsu and raku.

plan 13;

for '.= uc', '.=5', '.=^name', 'say .= uc', '(.= uc)', '{ .= uc }', '.= uc if 1' -> $code {
    throws-like "\$_ = 'a'; $code", X::Syntax::InfixInTermPosition, "$code is refused", infix => '.=';
}
given my $topic = 'a' {
    .=uc;
    is $_, 'A', '.=uc is the method call';
    is (.=lc), 'a', '... as a term';
    .="uc"();
    is $_, 'A', '... with a quoted name';
    .=&lc;
    is $_, 'a', '... with a routine';
}

sub optional-named($n, :$a = 42) { }
throws-like { optional-named(1, 2) }, Exception, 'too many arguments beside a named parameter',
    message => /'Too many positionals passed; expected 1 argument but got 2'/;
sub defaulted($n, $m = 3) { }
throws-like { defaulted(1, 2, 3) }, Exception, '... and beside a default',
    message => /'Too many positionals passed; expected 1 or 2 arguments but got 3'/;
