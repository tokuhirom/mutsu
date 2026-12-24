use Test;

plan 13;

sub refuses($code, $child, $parent, $description) {
    try EVAL $code;
    is $!.?message // '', "Package '$child' already has parent '$parent'", $description;
}

refuses 'my class P { }; my class C is P is P { }', 'C', 'P', 'twice in the header';
refuses 'my class P { }; my class C is P { also is P }', 'C', 'P', 'in the header and the body';
refuses 'my class P { }; my class C { also is P; also is P }', 'C', 'P', 'twice in the body';
refuses 'my class P { }; my class C is P hides P { }', 'C', 'P', 'is and hides';
refuses 'my class C is Int { also hides Int }', 'C', 'Int', 'also hides a parent';
refuses 'my class C is Any { also is Any }', 'C', 'Any', 'Any';
refuses 'my role R { also is Int; also is Int }', 'R', 'Int', 'a role';
refuses 'my role R is Int { also is Int }', 'R', 'Int', 'a role with a header';

lives-ok { EVAL 'my class P { }; my class Q is P { }; my class C is Q { also is P }' },
    'an ancestor of a parent may be a parent too';
lives-ok { EVAL 'my role R { }; my class C does R is R { }' }, 'a role that is both done and inherited';

for 'also is A, Int', 'also hides A, Int', 'also is rw, rw' -> $also {
    throws-like "my class A \{ }; my class B \{ $also }", X::Comp, "$also takes no list";
}
