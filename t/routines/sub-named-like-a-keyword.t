use Test;

# A statement keyword glued to an opening paren is a sub call, as in rakudo
# (#23216).

plan 28;

sub f(*@a) { @a.List }

{
    sub if($x) { "if$x" }
    sub unless($x) { "unless$x" }
    sub for($x) { "for$x" }
    sub given($x) { "given$x" }
    sub when($x) { "when$x" }
    sub with($x) { "with$x" }
    sub without($x) { "without$x" }
    sub while($x) { "while$x" }
    sub until($x) { "until$x" }
    is-deeply (f if(1), 2), ('if1', 2), 'if(...) as the first argument of a listop';
    is-deeply (f unless(1), 2), ('unless1', 2), 'unless(...)';
    is-deeply (f for(1), 2), ('for1', 2), 'for(...)';
    is-deeply (f given(1), 2), ('given1', 2), 'given(...)';
    is-deeply (f when(1), 2), ('when1', 2), 'when(...)';
    is-deeply (f with(1), 2), ('with1', 2), 'with(...)';
    is-deeply (f without(1), 2), ('without1', 2), 'without(...)';
    is-deeply (f while(1), 2), ('while1', 2), 'while(...)';
    is-deeply (f until(1), 2), ('until1', 2), 'until(...)';
    is-deeply (f 2, if(1)), (2, 'if1'), '... and as a later one';
    is with(3) ~ '!', 'with3!', '... in an expression';
    my @seen;
    @seen.push: 1 if 1;
    @seen.push: 2 if (1);
    @seen.push: 3 with (Any);
    is-deeply @seen, [1, 2], 'the modifiers still are';
    sub g(*%h) { %h<if> }
    is (g if => 1), 1, 'a pair is a named argument';
}

{
    sub do($x) { "do$x" }
    sub try($x) { "try$x" }
    sub gather($x) { "gather$x" }
    sub start(&x) { "start{x()}" }
    sub quietly($x) { "quietly$x" }
    sub sink($x) { "sink$x" }
    sub react($x) { "react$x" }
    is do(1), 'do1', 'do(...)';
    is try(1), 'try1', 'try(...)';
    is gather(1), 'gather1', 'gather(...)';
    is start({ 1 }), 'start1', 'start(...) of a block';
    is quietly(1), 'quietly1', 'quietly(...)';
    is sink(1), 'sink1', 'sink(...)';
    is react(1), 'react1', 'react(...)';
    is-deeply (f gather(1), 2), ('gather1', 2), '... as an argument';
    is (do { 5 }), 5, 'do is still a prefix';
    is (try { 6 }), 6, 'try too';
    is-deeply (gather { take 7 }).List, (7,), 'gather too';
    is (await start { 8 }), 8, 'start too';
    is (quietly { 9 }), 9, 'quietly too';
    is (quietly 9 + 1), 10, '... with an expression';
    is-deeply (sink 1), Nil, 'sink too';
}
