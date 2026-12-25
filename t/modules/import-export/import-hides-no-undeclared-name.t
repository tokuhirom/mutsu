use v6;
use Test;

# An `import` of a module the unit declares brings in its `is export`
# declarations and nothing else, so an undeclared name is still refused
# (#24122).

plan 12;

sub undeclared(Str $code, Str $name) {
    throws-like $code, X::Undeclared::Symbols,
        message => /'Undeclared routine:' \s+ $name ' used at line'/, $code;
}

# Rakudo keeps the exports of all these units in one place, so each has names
# of its own.
undeclared 'module M1 { constant pub1 is export = 1 }; import M1; say zork', 'zork';
undeclared 'module M2 { constant priv = 23 }; import M2; say priv', 'priv';
undeclared 'module M3 { enum E3 is export <a3 b3>; enum F3 <c3 d3> }; import M3; say c3', 'c3';
undeclared 'module M4 { constant pub4 is export(:x) = 1 }; import M4; say pub4', 'pub4';
undeclared 'module M5 { sub f5 is export { 3 } }; import M5; say Zork', 'Zork';
undeclared 'module M6 { sub f6 is export { 3 } }; import M6; f6; zork(3)', 'zork';
undeclared 'module M7 { sub f7 is export { 3 } }; { import M7; f7; zork }', 'zork';
throws-like 'module M8 { sub f8 is export { 3 } }; import M8; my Zork $x', X::Comp::Group,
    'an undeclared type is refused too';

is 'module M9 { constant pub9 is export = 1 }; import M9; pub9'.EVAL, 1, 'an exported constant';
is 'module M10 { constant pub10 is export(:x) = 1 }; import M10 :x; pub10'.EVAL, 1,
    '... under its tag';
is 'module M11 { enum E11 is export <a11 b11> }; import M11; b11.Int'.EVAL, 1,
    'an exported enum key';
is 'module M12 { module I { sub f12 is export { 3 } } }; import M12::I; f12'.EVAL, 3,
    'a routine of a nested module';
