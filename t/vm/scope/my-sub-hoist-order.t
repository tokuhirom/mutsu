use Test;

# A `my sub` of a routine body is registered at the body's entry only when
# something above its declaration can run it (#23855). Every way to run it
# there keeps working, and the declaration alone serves the rest.

plan 25;

# --- nothing above the declaration calls it ---
{
    sub f($n) {
        my $seen = $n;
        my sub bump() { $seen = $seen + 1; $seen }
        bump; bump;
        $seen
    }
    is f(1), 3, 'a sub writes a variable declared above it';
    is f(10), 12, 'and the second activation has a variable of its own';
}

{
    sub f($depth) {
        my $here = $depth;
        my sub show() { "<$here>" }
        my $inner = $depth ?? f($depth - 1) !! '';
        $inner ~ show()
    }
    is f(3), '<0><1><2><3>', 'each level of a recursion keeps its own cell';
}

{
    my class Rec {
        has $.log = '';
        method run($depth) {
            my Str $s = "d$depth";
            my sub note-it(Str $x) { $!log ~= "$s$x " }
            my sub twice(Str $x) { note-it($x); note-it($x) }
            twice('a');
            self.run($depth - 1) if $depth;
            twice('b');
            $!log
        }
    }
    is Rec.new.run(1), 'd1a d1a d0a d0a d0b d0b d1b d1b ', 'siblings and a recursive method';
}

{
    sub counters() {
        my $n = 0;
        my sub inc() { ++$n }
        &inc
    }
    my &a = counters();
    my &b = counters();
    a(); a(); b();
    is a(), 3, 'an escaped sub keeps the cell of its activation';
    is b(), 2, 'and so does the next one';
}

{
    sub f(@in) {
        my @out;
        my %seen;
        my sub keep($x) { @out.push($x) unless %seen{$x}++ }
        keep($_) for @in;
        @out.join(',')
    }
    is f([1, 2, 1, 3]), '1,2,3', 'an array and a hash declared above it';
    is f([3, 3]), '3', 'both empty in the next activation';
}

{
    sub f($flag) {
        my $v = 'start';
        my &before = { $v };
        my sub set($x) { $v = $x }
        return before() if $flag;
        set('changed');
        before()
    }
    is f(True), 'start', 'a return above any call';
    is f(False), 'changed', 'a closure made above the sub shares the variable';
}

{
    sub f() {
        my int $i = 1;
        my Int $j = 2;
        my sub add() { $i = $i + 1; $j = $j + 1; $i * $j }
        add; add
    }
    is f(), 12, 'native and typed variables';
    is f(), 12, 'the same again';
}

{
    sub f() {
        my Int $j = 2;
        my sub bad() { $j = 'x' }
        bad;
    }
    throws-like { f() }, X::TypeCheck::Assignment, 'the type of the variable holds in the sub';
}

# --- called above the declaration ---
{
    sub f() { my $r = g(5); my sub g($x) { $x * 2 }; $r }
    is f(), 10, 'called above its declaration';
}

{
    sub f() {
        my sub a() { b() ~ 'a' }
        my $r = a();
        my sub b() { 'b' }
        $r
    }
    is f(), 'ba', 'called above its declaration through a sibling';
}

{
    sub f() {
        my $r = a();
        my sub b() { 'b' }
        my sub a() { b() ~ 'a' }
        $r
    }
    is f(), 'ba', 'a sibling declared below runs first';
}

{
    sub f() {
        my $r = '';
        for 1..2 { $r ~= g($_) }
        my sub g($x) { "g$x" }
        $r
    }
    is f(), 'g1g2', 'called in a block above its declaration';
}

{
    sub f() {
        my &c = -> { g() };
        my $r = c();
        my sub g() { 'g' }
        $r
    }
    is f(), 'g', 'called by a closure above its declaration';
}

{
    sub f() {
        my &c = &g;
        my sub g() { 'value' }
        c()
    }
    is f(), 'value', 'read as a value above its declaration';
}

# --- phasers and handlers run out of the textual order ---
{
    my @log;
    sub f($early) {
        return 'early' if $early;
        my sub done() { @log.push('done') }
        LEAVE { done() }
        'late'
    }
    is f(False), 'late', 'LEAVE calls the sub';
    is @log.join, 'done', 'once';
    is f(True), 'early', 'a return above the declaration';
    is @log.join(' '), 'done done', 'LEAVE calls the sub there too';
}

{
    my @log;
    sub f() {
        CATCH { default { handle(.message) } }
        die 'oops' if @log.elems == 0;
        my sub handle($m) { @log.push($m) }
        'unreached'
    }
    f();
    is @log.join, 'oops', 'CATCH calls a sub declared below the exception';
}

# --- a block that is entered again ---
{
    sub f() {
        my @r;
        for 1..3 -> $i {
            my $sq = $i * $i;
            my sub sq() { $sq }
            @r.push(&sq);
        }
        @r.map({ .() }).join(',')
    }
    is f(), '1,4,9', 'each round of a loop has its own cell';
}
