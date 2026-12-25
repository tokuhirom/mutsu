use Test;

# The parts X::TypeCheck puts its message together from (#23911).

plan 9;

{
    my Int $x;
    try $x = "a";
    isa-ok $!, X::TypeCheck::Assignment;
    is $!.operation, 'assignment', 'operation';
    is $!.gotn, 'Str ("a")', 'gotn';
    is $!.expectedn, 'Int', 'expectedn';
    is $!.explain, 'expected Int but got Str ("a")', 'explain';
    is $!.priors, '', 'priors';
}

try { my Int $y := "a" }
is $!.operation, 'binding', 'a failed bind is a "binding"';

my $e = X::TypeCheck.new(operation => 'zork', got => 1, expected => Str);
is $e.explain, 'expected Str but got Int (1)', 'explain of one made by hand';
is $e.message, 'Type check failed in zork; expected Str but got Int (1)', 'its message';
