use Test;

# A loop body's scalars die with their iteration (#19546): each iteration is
# its own block entry, so the next iteration's collection runs the DESTROY of
# what the previous one declared. roast S12-construction/destruction.t's
# shape, for every loop kind: an object is made only while none has been
# destroyed yet, so exactly one is ever made. (rakudo 2026.11 prints "1 made,
# 1 destroyed" for each; mutsu used to make two, because a reused body slot
# held the previous iteration's value until the next declaration re-ran.)
#
# mutsu does this only while some DESTROY exists; without one it cannot be
# observed.

plan 8;

my @log;
my $made = 0;
class Obj { has $.n; submethod DESTROY { @log.push: $!n // 'd' } }

sub run(&loop) {
    @log = (); $made = 0;
    await start { loop() };
    "$made made, {+@log} destroyed"
}

is run({
    loop {
        $*VM.request-garbage-collection;
        my $o = (++$made; Obj.new) unless +@log;
        last if @log;
    }
}), '1 made, 1 destroyed', 'loop';

is run({
    my $n = 0;
    while $n++ < 1000 {
        $*VM.request-garbage-collection;
        my $o = (++$made; Obj.new) unless +@log;
        last if @log;
    }
}), '1 made, 1 destroyed', 'while';

is run({
    my $n = 0;
    repeat {
        $*VM.request-garbage-collection;
        my $o = (++$made; Obj.new) unless +@log;
        last if @log;
    } while $n++ < 1000;
}), '1 made, 1 destroyed', 'repeat';

is run({
    for ^1000 {
        $*VM.request-garbage-collection;
        my $o = (++$made; Obj.new) unless +@log;
        last if @log;
    }
}), '1 made, 1 destroyed', 'for over a range';

is run({
    for (^1000).list -> $x {
        $*VM.request-garbage-collection;
        my $o = (++$made; Obj.new) unless +@log;
        last if @log;
    }
}), '1 made, 1 destroyed', 'for over a list';

# Ending an iteration drops the slot's own reference only: a closure that
# captured the variable keeps its object.
{
    @log = ();
    my @keep;
    for ^3 -> $k { my $o = Obj.new(n => "c$k"); @keep.push: { $o.n } }
    $*VM.request-garbage-collection;
    is "{@keep.map({ $_() }).join(',')} / {@log.elems}", 'c0,c1,c2 / 0',
        'a captured variable outlives its iteration';
}

# A loop's value still comes from each iteration's own variable.
{
    my @r = do for ^3 { my $v = Obj.new(n => "v$_"); $v.n };
    is @r.join(','), 'v0,v1,v2', 'a collecting loop sees each iteration\'s scalar';
}

sub map-lifetime() {
    @log = ();
    my @seen;
    for (1..4).map({ Obj.new(n => $_) }) -> $o {
        $*VM.request-garbage-collection;
        @seen.push: $o.n ~ ':' ~ @log.elems;
    }
    $*VM.request-garbage-collection;
    @seen.push: 'end:' ~ @log.elems;
    @seen.join(' ')
}
is (await start { map-lifetime() }), '1:0 2:1 3:2 4:3 end:4',
    'a map-produced object dies after its for iteration';
