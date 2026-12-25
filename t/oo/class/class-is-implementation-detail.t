use Test;

# `is implementation-detail` marks a type (#24264).

plan 24;

class C is implementation-detail { method m { 5 } }
is C.^is-implementation-detail, 1, 'a class';
is C.HOW.is-implementation-detail(C), 1, '... asked through its HOW';
is C.new.m, 5, '... works as any other';
is C.^parents(:all).map(*.^name).join(' '), 'Any Mu', '... and has no parent of that name';
is C.new.^is-implementation-detail, 1, '... asked of an instance';

class Plain { }
is Plain.^is-implementation-detail, 0, 'a class without the mark';
class Child is C { }
is Child.^is-implementation-detail, 0, 'a subclass does not have it';
class Several is rw is implementation-detail is C { has $.a }
is Several.^is-implementation-detail, 1, 'among other traits';
is Several.new(a => 1).m, 5, '... of which one is a parent';
class Also { also is implementation-detail }
is Also.^is-implementation-detail, 1, 'also is implementation-detail';
class No is implementation-detail(0) { }
is No.^is-implementation-detail, 0, 'is implementation-detail(0)';
my class Lexical is implementation-detail { }
is Lexical.^is-implementation-detail, 1, 'a lexical class';

role R is implementation-detail { method r { 6 } }
is R.^is-implementation-detail, 1, 'a role';
class DoesR does R { }
is DoesR.^is-implementation-detail, 0, 'a class that does the role does not have it';
is DoesR.new.r, 6, '... and has its methods';
role Bare { }
is Bare.^is-implementation-detail, 0, 'a role without the mark';

grammar G is implementation-detail { token TOP { a } }
is G.^is-implementation-detail, 1, 'a grammar';
ok G.parse('a'), '... which parses';
module M is implementation-detail { }
is M.^is-implementation-detail, 1, 'a module';
subset S of Int is implementation-detail;
is S.^is-implementation-detail, 1, 'a subset';
subset T of Int;
is T.^is-implementation-detail, 0, 'a subset without the mark';
enum E is implementation-detail <a b>;
is E.^is-implementation-detail, 1, 'an enum';
is Int.^is-implementation-detail, 0, 'a built-in type';

throws-like 'class X is implementation-detial { }', X::Inheritance::UnknownParent, 'a misspelt one';
