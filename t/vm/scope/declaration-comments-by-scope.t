use Test;

# Declarations of one name in several scopes each have their own comment
# (#23631, found by RakuLaws).

plan 32;

{
    #| first
    multi sub f { }
    is &f.candidates[0].WHY.contents.join, 'first', 'a leading comment is of the candidate';
    nok &f.WHY.defined, 'and the multi itself has none';
}
{
    multi sub f { }
    #= second
    is &f.candidates[0].WHY.contents.join, 'second',
        'a candidate with the same body in another block has its own';
}
{
    multi sub f { }
    nok &f.candidates[0].WHY.defined, 'and one without a comment has none';
}
{
    #| Int
    multi sub f(Int) { }
    #= too
    multi sub f(Str) { }
    is &f.candidates[0].WHY.leading, 'Int', 'the leading comment of a candidate';
    is &f.candidates[0].WHY.trailing, 'too', 'and its trailing one';
    nok &f.candidates[1].WHY.defined, 'its sibling has none';
}
{
    #| only
    sub g(
        #| param
        Str $a,
        Int $b
    ) { }
    is &g.WHY, 'only', 'an only sub';
    is &g.signature.params[0].WHY, 'param', 'its parameter';
    nok &g.signature.params[1].WHY.defined, 'its parameter without a comment';
}
{
    sub g(Str $a,
        #| other
        Int $b
    ) { }
    nok &g.WHY.defined, 'a same-named sub without a comment';
    nok &g.signature.params[0].WHY.defined, 'its first parameter has none';
    is &g.signature.params[1].WHY, 'other', 'its second parameter has its own';
}
{
    #| the proto
    proto sub p(|) { * }
    #| the candidate
    multi sub p(Int) { }
    is &p.WHY, 'the proto', 'the comment of a proto is of the multi';
    is &p.candidates[0].WHY, 'the candidate', 'and the candidate has its own';
}
{
    #| class
    my class A {
        has $.x; #= attribute
        has $.y;
        #| method
        method m { }
    }
    is A.WHY, 'class', 'a lexical class';
    is A.^attributes[0].WHY, 'attribute', 'its attribute';
    nok A.^attributes[1].WHY.defined, 'its attribute without a comment';
    is A.^lookup('m').WHY, 'method', 'its method';
}
{
    my @a = (class {
        has $.first; has $.second; #= last
    }).^attributes;
    nok @a[0].WHY.defined, 'of two attributes on a line the first has no trailing comment';
    is @a[1].WHY, 'last', 'the last has it, in an anonymous class too';
}
{
    my @a = (class {
        has $.first; has $.second;
    }).^attributes;
    nok @a[1].WHY.defined, 'an attribute of another anonymous class has none';
}
{
    is (class {
        has $.attribute #= one
        #= two
        = 17;
    }).^attributes[0].WHY, 'one two', 'comments around an initialiser';
}
{
    #| plain
    my role Box { }
    #| generic
    my role Box[::T] { }
    is Box.WHY, 'plain', 'a role group has the comment of its plain role';
    is Box.^candidates[0].WHY, 'plain', 'the plain role';
    is Box.^candidates[1].WHY, 'generic', 'the generic role';
    ok Box.^candidates[1].WHY === Box.^candidates[1].WHY, 'one object each time';
}
{
    #| first
    my regex R { a }
    my grammar G {
        #| rule
        token R { a }
    }
    is &R.WHY, 'first', 'a lexical regex';
    is G.^lookup('R').WHY, 'rule', 'a same-named token of a grammar';
}
{
    my regex R { a }
    my grammar G {
        token R { a }
        #= other
    }
    nok &R.WHY.defined, 'a lexical regex without a comment';
    is G.^lookup('R').WHY, 'other', 'a token of a same-named grammar in another block';
}
{
    my grammar G {
        token R { a }
    }
    nok G.^lookup('R').WHY.defined, 'and one without a comment';
}
