use Test;

# rakudo reads an undeclared name with white space behind it as a call that
# takes arguments: an operator there starts an argument, or is the name of a
# further routine.

plan 12;

for '*', '**', '&&' -> $op {
    throws-like "say f $op 3", X::Syntax::Confused,
        reason => 'Two terms in a row', pre => "say f $op", "f $op 3";
}
throws-like 'say f < 3 > 2', X::Syntax::Confused, pre => 'say f < 3 >', 'f < 3 > 2';
throws-like 'f ||= 3', X::Comp::AdHoc, message => /'Prefix | requires an argument'/, 'f ||= 3';
throws-like 'sub f { }; f ||= 3', X::Comp::AdHoc, message => /'Prefix | requires an argument'/,
    '... behind a declared routine';

sub undeclared(Str $code, *@names) {
    throws-like $code, X::Undeclared::Symbols,
        unk_routines => { .keys.sort.List eqv @names.sort.List }, $code;
}
undeclared 'say f eq 3', 'f', 'eq';
undeclared 'my $x = f x 3', 'f', 'x';
undeclared 'say f min 3', 'f';
undeclared 'say 3 eq f', 'f';
undeclared 'say "f eq 3"; f(3)', 'f';
undeclared 'g=3', 'g';
