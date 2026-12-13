use Test;

# Same-named lexical routines in sibling blocks are different declarations,
# and each `.WHY` is its own `#|` comment (#21908, CommandLine::Usage's
# `t/10-parse.t`, which reads `&my-main.candidates[0].WHY` per block).

plan 6;

{
    #| first
    sub ss() { 1 }
    is ~&ss.WHY, 'first', 'the first block’s sub';
}
{
    #| second
    sub ss() { 2 }
    is ~&ss.WHY, 'second', 'the sibling block’s same-named sub';
}
{
    #| one
    multi mm('a') { 1 }
    is ~&mm.candidates[0].WHY, 'one', 'the first block’s multi candidate';
}
{
    #| two
    multi mm('run') { 3 }
    is ~&mm.candidates[0].WHY, 'two', 'the sibling block’s multi candidate';
}

#| top
sub top() { }
is ~&top.WHY, 'top', 'a lone named sub keeps its comment';
{
    sub ss() { 3 }
    nok &ss.WHY.defined, 'an undocumented same-named sub has none';
}
