use Test;

# A `:my $*x` declared in one proto candidate belongs to that candidate: a
# sibling candidate, its code blocks and its action see the caller's value
# (#20742).

plan 12;

my @seen;

grammar G {
    token TOP { <statement>+ % ';' }
    proto token statement {*}
    token statement:sym<for> { <sym> \s+ :my $*x = 'for'; \w+ { @seen.push("for body=$*x") } }
    token statement:while { while» \s+ :my $*x = 'while'; \w+ { @seen.push("while body=$*x") } }
    token statement:sym<next> { <sym> { @seen.push("next body=$*x") } }
}

class A {
    method statement:sym<for>($/)  { @seen.push("for action=$*x") }
    method statement:sym<next>($/) { @seen.push("next action=$*x") }
}

{
    my $*x = 'outer';
    ok G.parse('next;for a;while b;next', :actions(A)), 'parse succeeds';
    is-deeply @seen, [
        'next body=outer', 'next action=outer',
        'for body=for', 'for action=for',
        'while body=while',
        'next body=outer', 'next action=outer',
    ], 'each candidate sees only its own declaration';
    is $*x, 'outer', 'the caller binding is restored';
}

# A candidate that declares and then fails leaves nothing for the next one.
grammar B {
    regex TOP { <thing> }
    proto regex thing {*}
    regex thing:sym<a> { :my $*y = 'a'; a 'x' }
    regex thing:sym<b> { a { @seen.push("b sees $*y") } }
}

{
    @seen = ();
    my $*y = 'outer';
    ok B.parse('a'), 'backtracking proto parse succeeds';
    is-deeply @seen, ['b sees outer'], 'a failed candidate does not leak its declaration';
}

# The start rule is the proto.
{
    my $*x = 'outer';
    @seen = ();
    ok G.parse('next', :rule<statement>, :actions(A)), 'start-rule proto: next';
    is-deeply @seen, ['next body=outer', 'next action=outer'], 'start rule: sibling declaration not run';
    @seen = ();
    ok G.parse('for z', :rule<statement>, :actions(A)), 'start-rule proto: for';
    is-deeply @seen, ['for body=for', 'for action=for'], 'start rule: own declaration run';
}

# Through a no-capture call (`<.statement>`) the same holds.
grammar C {
    token TOP { <.statement> }
    proto token statement {*}
    token statement:sym<for> { <sym> :my $*x = 'for'; { @seen.push("c for=$*x") } }
    token statement:sym<next> { <sym> { @seen.push("c next=$*x") } }
}

{
    my $*x = 'outer';
    @seen = ();
    ok C.parse('next'), 'no-capture proto call parses';
    is-deeply @seen, ['c next=outer'], 'no-capture call: sibling declaration not run';
    @seen = ();
    C.parse('for');
    is-deeply @seen, ['c for=for'], 'no-capture call: own declaration run';
}
