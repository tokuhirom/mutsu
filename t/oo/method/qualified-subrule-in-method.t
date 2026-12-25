use v6;
use Test;

# A regex literal in a method names a rule of a grammar that the class body
# declares: `<In::as>` (#24286).
plan 20;

class Lexical {
    my grammar In {
        token as { a+ <b>? }
        token b { b }
    }
    has $.held = /<In::as>/;
    method plain { 'aaa' ~~ /^ <In::as> $/ }
    method nested { 'xaab' ~~ /<In::as>/ }
    method silent { 'xaa' ~~ /<.In::as>/ }
    method alias { 'xaa' ~~ /<y=In::as>/ }
    method value { my $r = rx/<In::as>/; 'xaa' ~~ $r }
    method subst { 'xaa'.subst(/<In::as>/, 'q') }
    method held-match { 'xaa' ~~ $!held }
    method inner { sub s { 'xaa' ~~ /<In::as>/ }; s }
}
is Lexical.plain<In::as>, 'aaa', 'a `my grammar` of the class body';
is Lexical.nested<In::as><b>, 'b', 'the rule finds the other rules of its grammar';
is Lexical.silent, 'aa', '`<.In::as>`';
nok Lexical.silent.hash, '`<.In::as>` captures nothing';
is Lexical.alias<y>, 'aa', '`<y=In::as>`';
is Lexical.value, 'aa', 'a regex held in a variable';
is Lexical.subst, 'xq', '.subst';
is Lexical.new.held-match, 'aa', 'a regex held in an attribute';
is Lexical.inner, 'aa', 'a sub in the method';

class Ours {
    our grammar In { token as { a+ } }
    method m { 'aaa' ~~ /^ <In::as> $/ }
}
is Ours.m<In::as>, 'aaa', 'an `our grammar`';

class Child {
    my grammar Base { token as { a+ } }
    my grammar In is Base { }
    method m { 'aaa' ~~ /^ <In::as> $/ }
}
is Child.m<In::as>, 'aaa', 'a rule the grammar inherits';

role Composed {
    my grammar In { token as { a+ } }
    method m { 'xaa' ~~ /<In::as>/ }
}
class DoesComposed does Composed { }
is DoesComposed.m, 'aa', 'a method of a role';

class First {
    my grammar Two { token t { a } }
    method inline { 'ab' ~~ /<Two::t>/ }
    method regex { /<.Two::t>/ }
    method inner { my regex q { <.Two::t> }; 'ab' ~~ /<q>/ }
}
class Second {
    my grammar Two { token t { b } }
    method inline { 'ab' ~~ /<Two::t>/ }
    method other { 'ab' ~~ First.regex }
    method regex { rx:i/<Two::t>/ }
}
is (First, Second, First, Second).map({ ~.inline }).join, 'abab', 'two classes, called in turn';
is 'ab' ~~ First.regex, 'a', 'a regex that a method returned, matched outside';
is Second.other, 'a', 'and matched in a class with a grammar of the same name';
is 'ab' ~~ Second.regex, 'b', 'with an adverb';
is First.inner, 'a', 'a regex declared in the method';
is 'xaxa'.subst(First.regex, '-', :g), 'x-x-', 'given to .subst';
is 'xaxa'.comb(First.regex).elems, 2, 'given to .comb';

class Holder { my grammar Held { token as { a+ } } }
throws-like q[class Other { method m { 'aaa' ~~ /^ <Held::as> $/ } }; Other.m], Exception,
    'another class does not see the grammar';
