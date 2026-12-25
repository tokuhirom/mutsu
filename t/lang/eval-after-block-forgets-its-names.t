use Test;

# Once an `EVAL` ran in a block, a later `EVAL` after the block still knew the
# names the block declared (#23883).

plan 11;

{ my $v1 = 10; is EVAL('$v1'), 10, 'the block names its variable' }
throws-like { EVAL '$v1' }, X::Undeclared, 'and the code after it does not';

package A { our $v2 = 10; is EVAL('$v2'), 10, 'a package body names its variable' }
throws-like { EVAL '$v2' }, X::Undeclared, 'and the code after it does not';

package B { our @v3 = 10; EVAL '1' }
throws-like { EVAL '@v3' }, X::Undeclared, 'the same for an array';

{ my $v4 = 10; is '$v4'.EVAL, 10, 'the method spelling in the block' }
throws-like { '$v4'.EVAL }, X::Undeclared, 'and after it';

# What a call does see.
{
    sub later($code) { EVAL $code }
    nok later('$declared-later.defined'), 'a variable declared after the call';
    my $declared-later;
}
{
    my $outer = 1;
    { my $inner = 2; is EVAL('$inner') + EVAL('$outer'), 3, 'names of both scopes' }
    is EVAL('$outer ~ "{ EVAL q[$outer] }"'), '11', 'an EVAL in an EVAL';
    is EVAL(do { my $code = '$outer'; EVAL '$code' }), 1, 'an EVAL in the argument of another';
}
