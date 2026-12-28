use Test;

plan 12;

sub error(Str $source) {
    try EVAL $source;
    $!
}

isa-ok error('f // 3'), X::Syntax::Regex::NullRegex, 'a regex starts the argument';
isa-ok error('f //= 3'), X::Syntax::Regex::NullRegex, 'the following = is outside the regex';
is error('f //= 3').pre, 'f //', 'the error points after the slashes';
isa-ok error('f < 3'), X::Comp::FailGoal, 'an unclosed list of words';
is error('f <= 3').dba, 'quote words', 'an equals sign can begin a word';
like error("say 1;\nf < 3").message, /'starter was at line 2'/, 'line of the opener';
is error('f & 3').message, 'Two terms in a row', 'the bare sigil is a complete term';
is error('f & 3').pre, 'f &', 'the error points behind the sigil';
is error('f #`(one) #`[two] , 3').infix, ',', 'embedded comments count as whitespace';
is EVAL('my \f = 1; f // 3'), 1, 'a defined term can be the left operand';
is EVAL('my \f = 1; f < 3'), True, 'a term can be compared';
is EVAL('sub f { 4 }; f() // 3'), 4, 'a call with parentheses is complete';
