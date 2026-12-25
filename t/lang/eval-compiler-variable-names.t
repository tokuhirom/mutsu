use Test;

# The compiler variables (`$?NAME`) are a closed set: another name is refused
# when the program is compiled, and a known one is a constant wherever it is
# written (#24018). This file passes under both mutsu and raku.

plan 20;

for '$?NOSUCH', '@?NOSUCH', '%?NOSUCH', '&?NOSUCH' -> $name {
    throws-like $name, X::Undeclared, "$name is refused", symbol => $name;
}
throws-like 'if False { $?NOSUCH }', X::Undeclared, 'and in code that does not run';
throws-like '$?NOSUCH = 1', X::Undeclared, 'and as the target of an assignment';


is $?TABSTOP, 8, '$?TABSTOP';
is "$?TABSTOP", '8', '$?TABSTOP in a string';
ok $?BITS == 64 | 32, '$?BITS';
is "$?BITS", $?BITS.Str, '$?BITS in a string';
isa-ok $?LANGUAGE-REVISION, Int, '$?LANGUAGE-REVISION';
is "$?LINE.^name()", 'Int', 'a method call after a constant in a string';

sub named { "in &?ROUTINE.name()" }
is named(), 'in named', '&?ROUTINE.name() in a string';
is { "takes &?BLOCK.arity()" }(), 'takes 0', '&?BLOCK.arity() in a string';

my &f = { "<{$_ // 'none'}>" };
is "call &f.(3)", 'call <3>', '&f.(...) in a string';
is "plain &f here", 'plain &f here', 'a bare &f in a string is text';
is "mail me&you.org", 'mail me&you.org', 'and so is one before a name';

my $code = { "<$_>" };
is "a $code.(3) b", 'a <3> b', '$code.(...) in a string';
my $nested = -> { -> $a { [$a, 5] } };
is "a $nested.().(3).[1] b", 'a 5 b', '... repeated, with a subscript after it';
is "a &f. b", 'a &f. b', 'a dot after a bare &f is text';
