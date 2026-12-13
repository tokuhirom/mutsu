use Test;

# Each multi family declared in its own block documents its own candidates:
# a `#|` comment is found by the candidate's declaration, not by its name
# and position alone (CommandLine::Usage's per-block `multi my-main`).

plan 6;

{
    #| first family
    multi f('a') { 1 }
    multi f('b') { 2 }
    is &f.candidates[0].WHY, 'first family', 'the first block documents its candidate';
}
{
    #| second family
    multi f('run') { 3 }
    is &f.candidates.elems, 1, 'the second block has its own family';
    is &f.candidates[0].WHY, 'second family', 'and its candidate has its own comment';
    is f('run'), 3, 'which it dispatches to';
}

#| one
multi h(Int) { }
#| two
multi h(Str) { }
is-deeply &h.candidates».WHY».Str, ('one', 'two'), 'candidates of one family keep their comments';

#| solo
sub s() { }
is &s.WHY, 'solo', 'a plain sub';
