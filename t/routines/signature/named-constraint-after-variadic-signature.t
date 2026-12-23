use Test;

plan 22;

# A named parameter after a positional slurpy is checked as any other (#23313).
sub plain(*@r, Int :$x) { $x }
is plain(1, x => 2), 2, 'a matching argument binds';
nok plain(1).defined, 'the argument may be omitted';
throws-like { plain(1, x => 'a') }, X::TypeCheck::Binding::Parameter,
    message => /'expected Int but got Str'/, 'a mismatched one is refused';
my %args = x => 'a';
throws-like { plain(1, |%args) }, X::TypeCheck::Binding::Parameter,
    'and so is one that comes from a flattened hash';
throws-like { plain(1, x => Nil) }, X::TypeCheck::Binding::Parameter, 'and Nil';

sub required(*@r, Int :$x!) { $x }
throws-like { required(1, x => 'a') }, X::TypeCheck::Binding::Parameter, 'a required one';
sub defaulted(*@r, Int :$x = 3) { $x }
throws-like { defaulted(1, x => 'a') }, X::TypeCheck::Binding::Parameter, 'one with a default';
is defaulted(1), 3, 'whose default still applies';
sub copied(*@r, Int :$x is copy) { $x }
throws-like { copied(1, x => 'a') }, X::TypeCheck::Binding::Parameter, 'an `is copy` one';
sub double(**@r, Int :$x) { $x }
throws-like { double(1, x => 'a') }, X::TypeCheck::Binding::Parameter, 'after a `**@r`';
my &pointy = -> *@r, Int :$x { $x };
throws-like { pointy(1, x => 'a') }, X::TypeCheck::Binding::Parameter, 'of a pointy block';
class C { method m(*@r, Int :$x) { $x } }
throws-like { C.m(1, x => 'a') }, X::TypeCheck::Binding::Parameter, 'of a method';

sub coerced(*@r, Str() :$x) { $x }
is-deeply coerced(1, x => 5), '5', 'a coercion type coerces';
sub listed(*@r, :@x) { @x }
throws-like { listed(1, x => 3) }, X::TypeCheck::Binding::Parameter, ':@x asks for a Positional';
sub code(*@r, :&by) { by(2) }
throws-like { code(1, by => 1) }, X::TypeCheck::Binding::Parameter, ':&by asks for a Callable';
is code(1, by => * + 1), 3, 'and takes a WhateverCode';
sub returning(*@r, Callable :&by) { by(2) }
throws-like { returning(1, by => * + 1) }, X::TypeCheck::Binding::Parameter,
    message => /'expected Callable[Callable] but got WhateverCode'/,
    '`Callable :&by` asks for a routine that returns a Callable';

sub constrained(*@items, Int :$value where * > 0) { $value }
dies-ok { constrained(:value(-1)) }, 'a where constraint is enforced';

# A call that lacks a required named argument is left to run time when the
# signature takes any number of positionals (#23314).
for '*@r', '**@r', '+@r', '|c' -> $slurpy {
    throws-like 'sub ty(' ~ $slurpy ~ ', Int :$x!) { 1 }; ty(1, 2)', X::AdHoc,
        message => /"Required named"/, "a missing named argument beside $slurpy is a run-time error";
}
