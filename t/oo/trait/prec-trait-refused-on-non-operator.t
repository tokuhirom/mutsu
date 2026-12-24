use Test;
use lib 't/lib';

# `is tighter`, `is looser`, `is equiv` and `is assoc` can only be applied to an
# operator (#23482, Rakudo 2026.12; before that they recorded a `.prec` on any
# routine, #21405).

plan 25;

sub refused($code, $declaring, $name, $what) {
    throws-like $code, X::Comp::Trait::Invalid, $what,
        :type<is>, :$declaring, :$name,
        reason  => 'can only be applied to operators',
        message => / "on $declaring" [" '$name'"]? " because:\n    can only be applied to operators" /;
}

refused 'sub foo($a, $b) is tighter(&infix:<+>) { }', 'sub', 'foo', 'is tighter on a sub';
refused 'sub foo($a, $b) is looser(&infix:<+>) { }', 'sub', 'foo', 'is looser on a sub';
refused 'sub foo($a, $b) is equiv(&infix:<+>) { }', 'sub', 'foo', 'is equiv on a sub';
refused 'sub foo($a, $b) is assoc<right> { }', 'sub', 'foo', 'is assoc on a sub';
refused 'sub foo($a, $b) is assoc("right") { }', 'sub', 'foo', 'is assoc with a parenthesized string';
refused 'sub foo($a, $b) is export is assoc<right> { }', 'sub', 'foo', 'behind another trait';
refused 'multi foo($a, $b) is assoc<right> { }', 'sub', 'foo', 'on a multi';
refused 'proto foo($a, $b) is assoc<right> {*}', 'sub', 'foo', 'on a proto';
refused 'sub term:<foo>() is assoc<right> { }', 'sub', 'term:<foo>', 'on a term';
refused 'my &f = sub ($a) is assoc<right> { }', 'sub', '', 'on an anonymous sub';
refused 'class C { method m($a) is assoc<right> { } }', 'method', 'm', 'on a method';
refused 'class C { method infix:<zz>($a) is assoc<right> { } }', 'method', 'infix:<zz>',
    'on a method named like an operator';
refused 'my &f = method ($a) is assoc<right> { }', 'method', '', 'on an anonymous method';
refused 'class C { submethod m($a) is assoc<right> { } }', 'submethod', 'm', 'on a submethod';
refused 'class C { proto method m($a) is assoc<right> {*} }', 'method', 'm', 'on a proto method';
refused 'grammar G { token t is assoc<right> { a } }', 'regex', 't', 'on a token';

# An operator of every category takes them.
sub infix:<qq>($a, $b) is equiv(&infix:<~>) { }
is-deeply &infix:<qq>.prec, {assoc => 'left', dba => 'concatenation', prec => 'r='}, 'is equiv on an infix';
sub infix:<qr>($a, $b) is assoc<right> { }
is &infix:<qr>.associative, 'right', 'is assoc on an infix';
sub prefix:<qp>($a) is looser(&prefix:<->) { }
is &prefix:<qp>.precedence, 'v:=', 'is looser on a prefix';
my &named = sub infix:<qs>($a, $b) is tighter(&infix:<+>) { };
is &named.precedence, 't@=', 'is tighter on an operator declared in an expression';
lives-ok { EVAL 'proto infix:<qt>($, $) is assoc<right> {*}' }, 'is assoc on an operator\'s proto';
lives-ok { EVAL 'multi postfix:<qu>($a) is assoc<right> { }' }, 'is assoc on a postfix multi';

my sub n { }
is-deeply &n.prec, {}, 'a plain sub has an empty .prec';

{
    use ExportComputedOpPrec;
    is 1 zz 2 + 3, '1|5', 'an operator a sub EXPORT bound under a computed name parses at its routine\'s .prec';
    is (1 zz 2) ~ 3, '1|23', '... which is concatenation\'s';
}
