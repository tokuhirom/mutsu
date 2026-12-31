use v6;
use Test;

# A `supply` block does the same whether a `react`, a `.tap`, an `await` or
# `.list` reads it: its CLOSE phasers run, the `whenever`s nested in it deliver
# their values, and a failure in one of them is the block's (issue #25018).

plan 24;

sub tapped(Supply $s) {
    my @log;
    my $over = Promise.new;
    $s.tap({ @log.push("v$_") },
        done => { @log.push('done'); $over.keep },
        quit => { @log.push("quit:{.message}"); $over.keep });
    await Promise.anyof($over, Promise.in(5));
    @log.join(' ')
}

sub reacted(Supply $s) {
    my @log;
    react { whenever $s { @log.push("v$_"); LAST @log.push('last'); QUIT { default { @log.push("quit:{.message}") } } } }
    @log.join(' ')
}

# --- await runs the CLOSE phasers

{
    my $closed = 0;
    is (await supply { whenever 1..2 { emit $_ }; CLOSE { $closed++ } }), 2, 'await gives the last value';
    is $closed, 1, '... and runs CLOSE of a block that ends at once';
}
{
    my $closed = 0;
    is (await supply { whenever Promise.kept(4) { emit $_ }; whenever 1..2 { emit $_; done }; CLOSE { $closed++ } }), 1,
        'await gives the last value before a done';
    is $closed, 1, '... and runs CLOSE after the done';
}
{
    my $closed = 0;
    my $s = supply { whenever 1..2 { die 'oops' }; CLOSE { $closed++ } };
    throws-like { await $s }, Exception, message => /oops/, 'await dies of a whenever that dies';
    is $closed, 1, '... and runs CLOSE';
}

# --- `done` and `last` in a whenever that await drives

{
    my @log;
    await supply { whenever 1..3 { emit $_; done; LAST @log.push('last') } };
    is @log.join(' '), '', 'done runs no LAST phaser';
}
{
    my @log;
    await supply { whenever 1..3 { emit $_; last if $_ == 2; LAST @log.push("last$_") } };
    is @log.join(' '), 'last2', 'last hands its value to LAST';
}
{
    my @log;
    my $v = await supply { whenever 1..2 { whenever Promise.kept(1) { emit 3; last; LAST @log.push("last$_") } } };
    # How often the inner one runs its LAST depends on the schedule, in Rakudo too.
    like "$v @log[]", /^ '3' [' last1'] ** 2..* $/, 'last in a nested whenever ends that one only';
}

# --- a whenever nested in the reader of a stage

{
    sub nested { supply { whenever Supply.from-list(3, 4).map(* + 1) { whenever Supply.interval(.03).head(2) { emit $_ } } } }
    is reacted(nested), 'v0 v0 v1 v1 last', 'a whenever nested over a mapped list, in a react';
    is tapped(nested), 'v0 v0 v1 v1 done', '... in a tap';
    is nested.list.join(' '), '0 0 1 1', '... in .list';
    is (await nested), 1, '... in an await';
}
{
    my $s = supply { whenever (1..3).Supply.grep(* > 1) { whenever Promise.in(.02) { emit 'p' } } };
    is reacted($s), 'vp vp last', 'a promise nested over a filtered list';
}

# --- two sources, the first of which ends at once

{
    my $s = supply { whenever (supply { emit 1 }) { emit $_ }; whenever Promise.kept(9) { emit $_ } };
    is tapped($s), 'v1 v9 done', 'a kept promise after a source that ends at once';
}

# --- failures of nested whenevers

{
    my $s = supply { whenever Promise.in(.01) { emit 3; whenever (supply { emit 7; die 'sd' }) { emit $_ } } };
    is tapped($s), 'v3 v7 quit:sd', 'values before the failure of a nested source arrive';
}
{
    my $s = supply { whenever Promise.in(.01) { emit 3; whenever Promise.broken('bk') { emit $_ } } };
    is tapped($s), 'v3 quit:bk', 'a nested broken promise quits the block';
}
{
    my $closed = 0;
    my $s = supply { whenever (supply { emit 7; emit 8 }) { die "y$_" }; CLOSE { $closed++ } };
    is tapped($s), 'quit:y7', 'a body that dies while its source starts quits the block';
    is $closed, 1, '... which runs its CLOSE phasers';
}
{
    my $closed = 0;
    my $s = supply { whenever 1..2 { die "x$_" }; CLOSE { $closed++ } };
    is reacted($s), 'quit:x1', 'a block that dies as it starts quits its reader in a react';
    is $closed, 1, '... and runs its CLOSE phasers';
}

# --- the source fails after `last`

{
    my $s = supply { whenever (supply { emit 7; die 'sd' }) { emit $_; last } };
    is tapped($s), 'v7 done', 'a tap hears nothing of a source that dies after last';
    is $s.list.join(' '), '7', '... nor does .list';
    is (await $s), 7, '... nor does await';
}
