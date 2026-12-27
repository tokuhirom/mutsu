use Test;

# `&infix:<nosuch>` names a routine like `&nosuch` does: when no such operator
# is declared, the compile ends (#24834).

sub error($code) { try { $code.EVAL }; $! }

for '&infix:<nosuch>', '&prefix:<nosuch>', '&postfix:<nosuch>',
    'my $x = &infix:<nosuch>' -> $code {
    my $error = error("if 0 \{ $code \}");
    isa-ok $error, X::Undeclared::Symbols, "$code is undeclared";
}

for 'constant X = &infix:<nosuch>', 'BEGIN &infix:<nosuch>',
    'my $x = BEGIN &infix:<nosuch>', '{ constant X = &infix:<nosuch>; 1 }' -> $code {
    like error($code).message,
        /'Could not find a compile-time-value for lexical &infix:<nosuch>'/,
        "$code has no compile-time value";
}

for 'equiv', 'tighter', 'looser' -> $trait {
    like error("sub infix:<xy>(\$a, \$b) is {$trait}(\&infix:<nosuch>) \{ 1 }; 1").gist,
        /'Could not find a compile-time-value for lexical &infix:<nosuch>'/,
        "is {$trait}(\&infix:<nosuch>) is refused";
}

# Operators that are there.
is &infix:<+>(1, 2), 3, 'a core operator';
is &infix:<R->(1, 5), 4, 'a reversed core operator';
is &infix:<!eq>('a', 'b'), True, 'a negated core operator';
is &infix:<![!%%]>(4, 2), True, 'a doubly negated core operator';
is &prefix:<[+]>(1, 2, 3), 6, 'a reduction';
is EVAL('constant X = &infix:<+>; X.(1, 2)'), 3, 'a core operator in a constant';
is EVAL('sub infix:<xy>($a, $b) { "$a-$b" }; &infix:<xy>(1, 2)'), '1-2', 'a declared operator';
is EVAL('sub infix:<xy>($a, $b) { "$a-$b" }; &infix:<Rxy>(1, 2)'), '2-1', 'a declared operator, reversed';
is EVAL('my $r = &infix:<xy>(1, 2); sub infix:<xy>($a, $b) { "$a-$b" }; $r'), '1-2',
    'an operator declared further down';
is EVAL('my &infix:<xy> = { "$^a-$^b" }; &infix:<xy>(1, 2)'), '1-2', 'an operator in a variable';
is EVAL('module M { our sub infix:<xy>($a, $b) is export { "$a-$b" } }; import M; &infix:<xy>(1, 2)'), '1-2',
    'an imported operator';

done-testing;
