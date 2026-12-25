use Test;

# Types of one name in several scopes each have their own comment (#23631).

plan 28;

{
    #| first
    my class K {
        #| x of the first
        has $.x;
    }
    is K.WHY, 'first', 'the comment of a class';
    is K.^attributes[0].WHY, 'x of the first', 'and of its attribute';
    ok $=pod[0] === K.WHY, 'it is the block of $=pod';
    ok $=pod[0].WHEREFORE === K, 'which documents the class';
}
{
    my class K { has $.x }
    nok K.WHY.defined, 'a class of that name in another block has none';
    nok K.^attributes[0].WHY.defined, 'nor has its attribute';
}
{
    #| third
    my class K {
        #| x of the third
        has $.x;
    }
    is K.WHY, 'third', 'a third one has its own';
    is K.^attributes[0].WHY, 'x of the third', 'and so has its attribute';
}

{
    #| plain
    my role R { has $.x }
    #| parametric
    my role R[::T] { }
    is R.WHY, 'plain', 'a role group has the comment of its plain role';
    nok R.^attributes[0].WHY.defined, 'its attribute has none';
}
{
    my role R { }
    nok R.WHY.defined, 'a role of that name in another block has none';
}
{
    #| other
    my role R {
        #| x of the other
        has $.x;
    }
    is R.WHY, 'other', 'and a third one its own';
    is R.^attributes[0].WHY, 'x of the other', 'with its attribute';
}

{
    #| enum one
    my enum E <a>;
    is E.WHY, 'enum one', 'the comment of an enum';
}
{
    my enum E <b>;
    nok E.WHY.defined, 'not of the next one';
}
{
    #| subset one
    my subset S of Int;
    is S.WHY, 'subset one', 'the comment of a subset';
}
{
    my subset S of Int;
    nok S.WHY.defined, 'not of the next one';
}
{
    #| grammar one
    my grammar G { }
    is G.WHY, 'grammar one', 'the comment of a grammar';
}
{
    my grammar G { }
    nok G.WHY.defined, 'not of the next one';
}
{
    #| package one
    my package P { }
    is P.WHY, 'package one', 'the comment of a package';
}
{
    my module P { }
    nok P.WHY.defined, 'not of the next one';
}

{
    my class Later { ... }
    #| done
    my class Later { }
    is Later.WHY, 'done', 'a class declared by a stub first';
}
{
    #| stub
    my class Later { ... }
    my class Later { }
    is Later.WHY, 'stub', 'the comment of the stub alone';
}
{
    my role LaterRole { ... }
    #| done
    my role LaterRole { }
    is LaterRole.WHY, 'done', 'a role declared by a stub first';
}

{
    class A {
        #| in A
        my class In { }
        method inner { In.WHY }
    }
    class B {
        my class In { }
        method inner { In.WHY }
    }
    is A.inner, 'in A', 'a class in a class';
    nok B.inner.defined, 'and one of that name in another class';
}
{
    sub f {
        #| in f
        my class In { }
        In.WHY
    }
    sub g {
        #| in g
        my class In { }
        In.WHY
    }
    is f, 'in f', 'a class in a sub';
    is g, 'in g', 'and in another sub';
}
