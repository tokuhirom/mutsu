use v6;
use Test;

# A tap of an on-demand supply is connected before its producer runs, so a
# producer that emits -- and finishes -- from another thread before it
# returns still reaches the consumer, and so does a derived stage over it
# (#19854). The consumer used to be wired only after the producer returned:
# every value fell into that window and the `done` arrived alone (the load-
# dependent `Supply.interval(...).head(3).map(...).list` answering `()`).

plan 7;

my $src = Supply.on-demand(-> $e {
    await start { $e.emit(1); $e.emit(2); $e.emit(3); $e.done }
});

is-deeply $src.list, (1, 2, 3), 'the producer\'s own tap sees every value';
is-deeply $src.map(* + 10).list, (11, 12, 13), 'a map stage over it';
is-deeply $src.grep(* > 1).list, (2, 3), 'a grep stage over it';
is-deeply $src.head(2).list, (1, 2), 'a head stage over it';
is-deeply $src.map(* * 2).head(2).list, (2, 4), 'stacked stages';

{
    my @got;
    my $p = Promise.new;
    $src.map(* * 2).tap({ @got.push($_) }, done => { $p.keep });
    await $p;
    is-deeply @got, [2, 4, 6], 'a tap sees every value before done';
}

{
    my @got;
    my $p = Promise.new;
    Supply.on-demand(-> $e { $e.emit(1); $e.emit(2); $e.done })
        .tap({ @got.push($_) }, done => { $p.keep });
    await $p;
    is-deeply @got, [1, 2], 'a synchronous producer delivers each value once';
}
