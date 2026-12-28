use Test;
use lib 't/lib';

# A scope cannot declare again what a `use` or an `import` has put in it
# (#25187). Another scope can, and a `multi` adds a candidate.

sub refused(Str $code, Str $message, Str $why) {
    throws-like $code, X::Redeclaration, message => $message, $why;
}
sub symbol($name) { "Redeclaration of symbol '$name'." }
sub routine($name) { "Redeclaration of routine '$name'. Did you mean to declare a multi-sub?" }
my $use = 'use ImportRedeclaration;';

refused "$use sub one \{ }", symbol('&one'), 'a sub';
refused "sub one \{ }; $use", symbol('&one'), 'a sub declared ahead of the use';
refused "$use my &one = \{ }", symbol('&one'), 'a code variable';
refused "$use my token one \{ a }", symbol('&one'), 'a token';
refused "$use my method one \{ }", symbol('&one'), 'a lexical method';
refused "$use multi sub one(Int) \{ }", routine('one'), 'a multi beside a plain sub';
refused "$use sub many \{ }", symbol('&many'), 'a sub beside a multi';
refused "$use proto sub family(|) \{*}", routine('family'), 'a second proto';
refused "$use sub infix:<⊗>(\$a, \$b) \{ }", symbol('&infix:<⊗>'), 'an operator';
refused "$use sub code \{ }", symbol('&code'), 'a code constant';
refused "$use sub deep \{ }", symbol('&deep'), 'a sub that an inner module exports';
refused "$use sub taken \{ }", symbol('&taken'), 'an exported method';

refused "$use my \$value", symbol('$value'), 'a variable';
refused "my \$value; $use", symbol('$value'), 'a variable declared ahead of the use';
refused "$use my (\$other, \$value)", symbol('$value'), 'a variable of a group';
refused "$use constant \$value = 1", symbol('$value'), 'a constant';
refused "$use our \@list", symbol('@list'), 'a package array';
refused "$use my \$fixed", symbol('$fixed'), 'a variable named as a constant';

refused 'use ImportRedeclaration :extra; sub tagged { }', symbol('&tagged'), 'under a tag';
refused 'need ImportRedeclaration; import ImportRedeclaration; sub one { }', symbol('&one'),
    'after an import';
refused "\{ $use sub one \{ } }", symbol('&one'), 'in a block';
refused "class A \{ $use sub one \{ } }", symbol('&one'), 'in a class';
refused "unit module Z; $use sub one \{ }", symbol('&one'), 'in a unit module';
refused 'module L { sub f is export { } }; import L; sub f { }', symbol('&f'),
    'from a module of the same file';
refused 'use ImportRedeclarationHook "f"; sub f { }', symbol('&f'), 'from an EXPORT hook';
refused 'use ImportRedeclarationHook "f"; my $always', symbol('$always'),
    'a variable from an EXPORT hook';
refused 'use Test; sub ok { }', symbol('&ok'), 'a routine of Test';
refused 'use Test; multi sub diag(Int) { }', routine('diag'), 'a multi beside a sub of Test';

is EVAL("$use multi sub many(Str) \{ 'own' }; many('a') ~ many(1)"), 'ownmany', 'a multi candidate';
is EVAL("$use multi sub family(Str) \{ 'own' }; family('a') ~ family(1)"), 'ownfamily',
    'a candidate of an imported proto';
is EVAL("$use (do \{ sub one \{ 'own' }; one() }) ~ one()"), 'ownone', 'a sub of a nested block';
is EVAL("$use sub f(\$value) \{ my \@list = 1; \$value ~ \@list }; f(1)"), '11', 'a sub of its own';
is EVAL("$use sub tagged \{ 'own' }; tagged()"), 'own', 'a tag that is not imported';
is EVAL("$use sub private \{ 'own' }; private()"), 'own', 'a sub that is not exported';
is EVAL("need ImportRedeclaration; sub one \{ 'own' }; one()"), 'own', 'a need imports nothing';
is EVAL("$use $use one()"), 'one', 'the same module twice';
is EVAL('{ use ImportRedeclarationHook "f"; }; use ImportRedeclarationHook "g"; sub f { 1 }; f() ~ g()'),
    '1hooked', 'a hook that got other arguments';

# What a module imports is no member of it.
is EVAL("module K \{ $use our sub own \{ one() } }; K::own() ~ K::.keys.sort"), 'one&own',
    'the members of a module that imports';
is EVAL("module K2 \{ $use }; K2::<&one>:exists"), False, 'an import looked up as a member';
is EVAL("module K3 \{ our sub one \{ 'own' }; \{ $use one() } }; K3::<&one>:exists"), True,
    'a member beside an import of its name';

done-testing;
