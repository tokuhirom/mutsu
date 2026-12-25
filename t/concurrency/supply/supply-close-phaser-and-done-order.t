use Test;

# Which CLOSE phasers of a supply block run, and whether they run before or
# after the block's `done` (#23406). Rakudo tears a block down before its `done`
# when a `done` or `last` in it ended it, and when its only `whenever` is its
# last statement; otherwise after.

plan 18;

my @log;
sub trace(&block, &drive = -> $ { }) {
    @log = ();
    my $p = Supplier.new;
    block($p.Supply).tap({ @log.push: "x$_" }, done => { @log.push: 'done' }, quit => { @log.push: 'quit' });
    drive($p);
    @log.join(' ')
}
sub C($name = 'C') { @log.push: $name }
my &one = { .emit(1); .done };
sub cold() { Supply.from-list(1, 2) }

is trace(-> $s { supply { whenever $s { emit $_ }; CLOSE C } }, &one), 'x1 done C', 'CLOSE last: done first';
is trace(-> $s { supply { CLOSE C; whenever $s { emit $_ } } }, &one), 'x1 C done', 'the only whenever last: CLOSE first';
is trace(-> $s { supply { CLOSE C; emit 9; whenever $s { emit $_ } } }, &one), 'x9 x1 C done', '... after other statements';
is trace(-> $s { supply { CLOSE C; if 1 { whenever $s { emit $_ } } } }, &one), 'x1 done C', '... not inside an `if`';
is trace(-> $s { supply { CLOSE C; whenever $s { emit $_; whenever Supply.from-list(7) { emit $_ } } } }, &one),
    'x1 x7 done C', '... nor with a nested whenever';
is trace(-> $s { supply { CLOSE C; my $z = supply { whenever cold() { emit $_ } }; whenever $s { emit $_ } } }, &one),
    'x1 C done', 'a whenever of another supply block does not count';

is trace(-> $ { supply { whenever cold() { emit $_ }; CLOSE C } }), 'x1 x2 done C', 'cold, CLOSE last';
is trace(-> $ { supply { CLOSE C; whenever cold() { emit $_ } } }), 'x1 x2 C done', 'cold, the only whenever last';
is trace(-> $ { supply { CLOSE C; whenever cold() { }; whenever cold() { } } }), 'done C', 'cold, two whenevers';
is trace(-> $ { supply { whenever cold() { emit $_; last if $_ == 1; LAST C 'L' }; CLOSE C } }), 'x1 L C done', 'cold, `last`';
is trace(-> $ { supply { whenever cold() { emit $_; done }; CLOSE C } }), 'x1 C done', 'cold, `done`';
is trace(-> $ { supply { whenever Supply.from-list() { emit $_ ; LAST C 'L' }; CLOSE C } }), 'L done C', 'cold and empty';

is trace(-> $s { supply { if 1 { CLOSE C }; whenever $s { emit $_ } } }, &one), 'x1 done', 'CLOSE in an `if` never runs';
is trace(-> $s { supply { { CLOSE C }; whenever $s { emit $_ } } }, &one), 'x1 done', 'CLOSE in a bare block never runs';
is trace(-> $s { supply { for 1 { CLOSE C }; whenever $s { emit $_ } } }, &one), 'x1 done', 'CLOSE in a `for` never runs';
is trace(-> $s { supply { whenever $s { emit $_; CLOSE C } } }, &one), 'x1 done', 'CLOSE in a whenever never runs';
is trace(-> $s { supply { whenever $s { emit $_; CLOSE C 'in' }; CLOSE C 'out' } }, &one),
    'x1 done out', '... and the CLOSE of the block does';
is trace(-> $s { supply { whenever $s { emit $_; done; CLOSE C } } }, &one), 'x1 done', '... nor after `done`';
