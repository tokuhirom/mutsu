use Test;

# A `rule`/`token` returns one match: no caller can backtrack into it, so the
# `||` fallback of a branch that already matched must never run -- not even
# when the engine cannot prove the call is free of left recursion and walks
# the candidates eagerly (#20715, Alma's `[<identifier> || <.panic(...)>]`).

plan 6;

my @fallbacks;

grammar G {
    token TOP { <stmts> }
    rule stmts { [<stmt> ]* }
    proto token stmt {*}
    rule stmt:sym<func> {
        func» [<ident> || <.panic("identifier")>] '(' ')'
        [<block> || <.panic("block")>]
    }
    # A method call the left-recursion analysis cannot see through.
    token stmt:sym<num> { <num> }
    method num { /\d+/(self) }
    token block { '{' ~ '}' [<.ws> <stmts>] }
    method panic($what) { @fallbacks.push($what); die "expected $what" }
}

class Actions {
    has @.seen;
    method stmt:sym<func>($/) { @!seen.push(5 ~~ Int) }
}

my $actions = Actions.new;
my $m = G.parse('func j() { 1 }', :$actions);
ok $m, 'a ratcheted proto candidate with a ||-fallback parses';
is $m<stmts><stmt>[0]<ident>.Str, 'j', 'the first branch is the one taken';
is-deeply @fallbacks, [], 'no ||-fallback ran speculatively';
is-deeply $actions.seen, [True], 'a smartmatch in the action is not poisoned';

grammar L {
    token TOP { <s> }
    proto token s {*}
    rule s:a { a [<ident> || { @fallbacks.push('L') } <!>] <?> }
    token s:e { <foo> }
    method foo { /\d+/(self) }
}

@fallbacks = ();
ok L.parse('a j'), 'a rule followed by more pattern parses';
is-deeply @fallbacks, [], 'its matched ||-branch is not re-entered for more ends';
