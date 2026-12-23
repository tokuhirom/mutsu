use v6;
use Test;

plan 13;

# `next`, `last` and `die` in the body of a `whenever` in a `supply` block
# concern that `whenever` or that block, not the code that emitted (#23401).

my @log;

sub trace($supply, &feed = -> { }) {
    @log = ();
    $supply.tap({ @log.push: $_ },
        done => { @log.push: 'done' },
        quit => { @log.push: "quit {.message}" });
    feed();
    @log.join(' ');
}

{
    my $p = Supplier.new;
    my $emitted = 0;
    my $s = supply { whenever $p.Supply { emit $_; last if $_ == 2; LAST { @log.push: 'LAST' } } }
    is trace($s, { for 1..3 { $p.emit($_); $emitted++ } }), '1 2 LAST done',
        'last ends the whenever, and the supply with it';
    is $emitted, 3, 'the loop that emits goes on';
}

{
    my $p = Supplier.new;
    my $q = Supplier.new;
    my $s = supply {
        whenever $p.Supply { emit $_; last if $_ == 2; LAST { @log.push: 'LAST' } }
        whenever $q.Supply { emit "q$_" }
    }
    is trace($s, { $p.emit($_) for 1..3; $q.emit(1); $p.emit(4); $p.done; $q.done }),
        '1 2 LAST q1 done', 'the other whenever goes on, and LAST runs once';
}

{
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { next if $_ == 2; emit $_ } }
    is trace($s, { $p.emit($_) for 1..3; $p.done }), '1 3 done', 'next leaves the body';
}

{
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { emit $_; done; LAST { @log.push: 'LAST' } } }
    is trace($s, { $p.emit(1); $p.done }), '1 done', 'no LAST and no second done after `done`';
}

{
    my $p = Supplier::Preserving.new;
    $p.emit($_) for 1..3;
    my $s = supply { whenever $p.Supply { emit $_; last if $_ == 2 } }
    is trace($s), '1 2 done', 'last in the replay of a Supplier::Preserving';
}

{
    my $p = Supplier::Preserving.new;
    $p.emit($_) for 1..3;
    my $s = supply { whenever $p.Supply { next if $_ == 2; emit $_ } }
    is trace($s, { $p.emit(4) }), '1 3 4', 'next in the replay of a Supplier::Preserving';
}

{
    my $p = Supplier::Preserving.new;
    $p.emit($_) for 1..2;
    my $s = supply { whenever $p.Supply { die 'oops' if $_ == 2; emit $_ } }
    is trace($s), '1 quit oops', 'die in the replay of a Supplier::Preserving';
}

{
    my $s = supply { whenever Supply.from-list(1..3) { emit $_; last if $_ == 2; LAST { @log.push: 'LAST' } } }
    is trace($s), '1 2 LAST done', 'last over a source that has its values';
}

{
    my $p = Supplier.new;
    my $inner = supply { whenever $p.Supply { emit $_ } }
    my $s = supply { whenever $inner { emit $_; last if $_ == 2; LAST { @log.push: 'LAST' } } }
    is trace($s, { $p.emit($_) for 1..3 }), '1 2 LAST done', 'last over another supply block';
}

{
    my $done = Promise.new;
    @log = ();
    my $s = supply { whenever Supply.interval(.01) { next if $_ == 1; emit $_; last if $_ == 3; LAST { @log.push: 'LAST' } } }
    $s.tap({ @log.push: $_ }, done => { $done.keep });
    await Promise.anyof($done, Promise.in(20));
    is @log.join(' '), '0 2 3 LAST', 'next and last over an interval';
}

for Supply.from-list(1, 2), 'a source that has its values', Supplier.new, 'a live source' -> $source, $what {
    @log = ();
    my $live = $source ~~ Supplier;
    {
        my $s = supply { whenever $live ?? $source.Supply !! $source { die 'oops' if $_ == 2; emit $_ } }
        $s.tap({ @log.push: $_ }, quit => { @log.push: "quit {.message}" });
        if $live { $source.emit($_) for 1, 2 }
        CATCH { default { @log.push: 'CATCH' } }
    }
    is @log.join(' '), '1 quit oops', "a CATCH around the tap does not see the body die, over $what";
}
