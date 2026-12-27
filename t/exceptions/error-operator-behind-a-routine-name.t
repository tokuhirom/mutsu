use Test;

# rakudo reads a bare name that is no term as a call, and looks for its first
# argument where the operator stands (#24380).

plan 55;

sub compile-error(Str $code) {
    try EVAL $code;
    $! ~~ X::Comp ?? $! !! Nil
}

# A declared routine, one declared later, a core one, and a name nobody declares.
my @templates = 'sub f { 3 }; f OP 3', 'f OP 3; sub f { 3 }', 'abs OP 3', 'nosuch OP 3';
my @operators = '=', '==', '===', '>=', '>', '..', '..^', '∈', '≤', '∪', '×';
for @templates -> $template {
    for @operators -> $op {
        my $code = $template.subst('OP', $op);
        my $error = compile-error $code;
        is $error.?infix, $op, "$code names the operator";
    }
}

# Where a term belongs inside another expression.
my @nested = 'my $f = 1; say f = 3', 'my $x; my $f; $x = f = 3', 'my $f = 1; (f = 3)',
    'Foo = 3', 'my @a = [f = 3]';
for @nested -> $code {
    is compile-error($code).?infix, '=', $code;
}
is compile-error('my $f; f .= new').?infix, '.=', 'a mutating method call';

is compile-error('my $f = 1; f = 3').pre.chars, 'my $f = 1; f ='.chars,
    'the error points behind the operator';
like compile-error('sub f { }; f += 3').message, /'Prefix + requires an argument'/,
    'an operator that starts with a prefix';

# A term, a call with parentheses and a name without white space are operands.
is EVAL('my \f = 3; f == 3'), True, 'a sigilless variable';
is EVAL('sub f { 3 }; f() == 3'), True, 'a call with parentheses';
is EVAL('sub f { 3 }; f==3'), True, 'no white space behind the name';
