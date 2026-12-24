use Test;

# A sub named as an operator is an `Operator`, a subclass of `Sub` (#23481,
# Rakudo 2026.12).

plan 48;

sub infix:<zz>($a, $b) is assoc<right> { $a }
sub prefix:<zp>($a) { $a }
sub plain($a) { $a }
sub without-id($code) { $code.raku.subst(/'|' \d+/, '') }

isa-ok &infix:<zz>, Operator, 'an infix';
isa-ok &infix:<zz>, Sub, '... is still a Sub';
isa-ok &prefix:<zp>, Operator, 'a prefix';
isa-ok &infix:<+>, Operator, 'a built-in operator';
isa-ok &postcircumfix:<[ ]>, Operator, 'a postcircumfix';
is &infix:<zz>.^name, 'Operator', '.^name';
nok &plain ~~ Operator, 'a plain sub is none';
nok &sin ~~ Operator, 'nor is a built-in function';
is &plain.^name, 'Sub', 'its .^name';
{
    sub term:<zt>() { 1 }
    nok &term:<zt> ~~ Operator, 'nor is a term';
}
{
    my multi infix:<zm>($a, $b) { 1 }
    my multi infix:<zm>($a) { 1 }
    isa-ok &infix:<zm>, Operator, 'a multi\'s dispatcher';
    isa-ok &infix:<zm>.candidates[0], Operator, 'a multi\'s candidate';
}
isa-ok (sub infix:<ze>($a, $b) { }), Operator, 'an operator declared in an expression';

is-deeply Operator.^mro.map(*.^name).List, <Operator Sub Routine Block Code Any Mu>, 'the MRO';
ok Operator ~~ Sub, 'the type object is a Sub';
is Operator.raku, 'Operator', 'its .raku';

is &infix:<zz>.category, 'infix', '.category of an infix';
is &prefix:<zp>.category, 'prefix', '... of a prefix';
is &postcircumfix:<[ ]>.category, 'postcircumfix', '... of a postcircumfix';
is &plain.category, '', '... of a plain sub';
is &infix:<zz>.associative, 'right', '.associative';
is &infix:<+>.precedence, 't=', '.precedence';
is &infix:<&&>.thunky, '.t', '.thunky';
is &plain.thunky, '', '... of a plain sub';
is-deeply &infix:<==>.iffy, True, '.iffy of a comparison';
is-deeply &infix:<+>.iffy, False, '... of an addition';
is-deeply &plain.iffy, 0, '... of a plain sub';
isa-ok &infix:<+>.properties, OperatorProperties, '.properties';
is &infix:<+>.properties.associative, 'left', '... holds the associativity';
nok &plain.properties.defined, '... is undefined for a plain sub';

is without-id(&infix:<zz>), 'operator infix:<zz> ($a, $b) { #`(Operator) ... }', '.raku';
is without-id(&plain), 'sub plain ($a) { #`(Sub) ... }', '.raku of a plain sub';
{
    my proto infix:<zq>($, $) {*}
    my multi infix:<zq>($a, $b) { 1 }
    is &infix:<zq>.raku, 'proto operator infix:<zq> ($, $) {*}', '.raku of a proto';
    is without-id(&infix:<zq>.candidates[0]),
        'multi operator infix:<zq> ($a, $b) { #`(Operator) ... }', '.raku of a candidate';
}
is &infix:<zz>.gist, '&infix:<zz>', '.gist';

sub takes-operator(Operator $op) { $op(1, 2) }
is takes-operator(&infix:<+>), 3, 'binds an Operator parameter';
throws-like { my &f = &plain; takes-operator(&f) }, X::TypeCheck::Binding, 'which refuses a plain sub';
multi which(Operator $) { 'operator' }
multi which(Sub $) { 'sub' }
is which(&infix:<zz>), 'operator', 'multi dispatch prefers Operator';
is which(&plain), 'sub', '... and takes Sub for a plain sub';

# Priming gives a plain Sub with a name of its own.
is &infix:<zz>.assuming(1).^name, 'Sub', 'a primed operator is a Sub';
is &infix:<zz>.assuming(1).name, 'assumed.infix:<zz>', '... named after it';
is-deeply &infix:<zz>.assuming(1).prec, {}, '... with no precedence';
is &infix:<zz>.assuming(1)(2), 1, '... and callable';
is &infix:<+>.assuming(1).name, 'assumed.infix:<+>', 'the same for a built-in';
is &infix:<+>.assuming(1)(2), 3, '... which is callable too';
is &plain.assuming(1).name, 'assumed.plain', 'a plain sub';
is &plain.assuming(1).gist, '&assumed.plain', '... and its .gist';
is (sub ($a) { }).assuming(1).name, 'assumed.', 'an anonymous sub';
