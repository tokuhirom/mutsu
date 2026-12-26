use Test;

# A control statement whose block was read as part of its header.

plan 22;

for 'for 1.. { }', 'for 1, { }', 'while 1.. { }', 'if 1 + { }', 'unless 1, { }', 'with 1, { }',
    'if 1 { } elsif 2, { }', 'supply { whenever 1, { } }' -> $code {
    throws-like $code, X::Comp::Group, "$code",
        message => /'Expression needs parens to avoid gobbling block'/;
}
{
    try EVAL 'for 1, { }';
    is $!.sorrows[0].^name, 'X::Syntax::BlockGobbled', 'the sorrow';
    is $!.panic.^name, 'X::Syntax::Missing', 'the panic';
}
{
    try EVAL 'if say 1, { }';
    like $!.message, /"Function 'say' needs parens to avoid gobbling block"/, 'a routine took it';
    is $!.sorrows[0].what, 'say', 'and is named';
}
throws-like 'for 1..3', X::Syntax::Missing, 'no block at all', what => 'block';
{
    try EVAL 'for(0..5) { }';
    is $!.^name, 'X::Comp::Group', 'for( ) in front of a block';
    is $!.sorrows[0].^name, 'X::Syntax::KeywordAsFunction', 'its sorrow';
    like $!.panic.message, /'Unexpected block in infix position'/, 'its panic';
}
is EVAL('my $n = 0; for (0..5) { $n++ }; $n'), 6, 'for ( ) with a space';
is EVAL('my $n = 0; if (1, { 2 }) { $n++ }; $n'), 1, 'a block in parentheses belongs to the list';

# Statement prefixes in front of `use`, `need` and `no`.
lives-ok { EVAL 'try need Test; 1' }, 'try need';
is EVAL('eager use Test; 3'), 3, 'eager use';
is EVAL('quietly no strict; 3'), 3, 'quietly no';
throws-like 'try need No::Such::Module::At::All', X::CompUnit::UnsatisfiedDependency,
    'a missing module is not caught by the try';
