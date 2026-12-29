use Test;

# A routine of a nested scope declares no name outside of it, whatever the case
# of the name; and a misspelled name is answered with every name of the unit's
# top level (#25235, #24254).

plan 31;

sub refused($code, $name, $what) {
    throws-like $code, X::Undeclared::Symbols, $what, message => /«$name» .* 'used at line'/;
}

refused 'module M { sub O { 3 } }; say O', 'O', 'a sub of a module body';
refused 'module M { our sub O { 3 } }; say O', 'O', 'an our sub of a module body';
refused 'class C { sub O { 3 } }; say O', 'O', 'a sub of a class body';
refused '{ sub O { 3 } }; say O', 'O', 'a sub of a block';
refused '{ sub O { 3 } }; say O()', 'O', 'the call form';
refused '{ sub O { 3 } }; say O.uc', 'O', 'an invocant';
refused 'sub f { sub O { 3 }; O }; say O', 'O', 'a sub of a routine body';

is EVAL('{ sub O { 3 }; O }'), 3, 'the scope itself has the routine';
is EVAL('{ sub O { 3 }; { O } }'), 3, 'and a scope nested in it';
is EVAL('class WithSub { sub O { 3 }; method m { O } }; WithSub.m'), 3, 'and a method of the class';
is EVAL('sub f { sub O { 3 }; O }; f'), 3, 'and the routine around it';
is EVAL('{ sub O { 3 } }; my \O = 4; O'), 4, 'a sigilless variable of the name';
is EVAL('{ sub O { 3 } }; sub f(\O) { O }; f 2'), 2, 'a sigilless parameter of the name';
is EVAL('{ sub O { 3 } }; my &O = { 7 }; O()'), 7, 'a code variable of the name';
is EVAL('{ sub Q { 3 } }; my enum E1 <Q P>; Q.key'), 'Q', 'an enum key of the name';
is EVAL('{ sub O { 3 } }; my class O { }; O.^name'), 'O', 'a class of the name';
is EVAL('{ sub O { 3 } }; my %h = O => 1; %h<O>'), 1, 'the key of a pair';
is EVAL('{ sub Inf { 3 } }; Inf'), Inf, 'a core term of the name';
is EVAL('my module M { sub O is export { 3 } }; import M; O'), 3, 'an imported routine';

sub offers($code, $what) {
    throws-like $code, X::Undeclared::Symbols, $what, message => /'Did you mean \'alpha\''/;
}

offers 'constant alpha = 1; say alphb', 'a constant is offered';
offers 'constant &alpha = { 1 }; say alphb', 'a code constant is offered';
offers 'my \alpha = 1; say alphb', 'a sigilless variable is offered';
offers 'my enum E2 <alpha beta>; say alphb', 'an enum key is offered';
offers 'my class alpha { }; say alphb', 'a class is offered';
offers 'my subset alpha of Int; say alphb', 'a subset is offered';
offers 'my module alpha { }; say alphb', 'a module is offered';
throws-like '{ constant alpha = 1 }; say alphb', X::Undeclared::Symbols,
    'a constant of a block is not offered', message => { !.contains('Did you mean') };

# An our sub of a package that an EVAL declared, as a term.
EVAL 'module FromEval { our sub f($x = 9) { $x }; our sub F { 8 } }';
is FromEval::f, 9, 'the sub of an EVALed package as a term';
is FromEval::f(7), 7, 'and called with an argument';
is FromEval::F, 8, 'a capitalised one';
throws-like { FromEval::g }, Exception, 'a name the package does not have',
    message => /"Could not find symbol '&g' in 'FromEval'"/;
