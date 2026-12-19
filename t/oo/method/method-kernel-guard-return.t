use Test;

# A method whose leading `return if ...` a kernel answers without a frame,
# the frame running the rest of the body when the guard does not return.

plan 12;

class Lazy {
    has $.calls = 0;
    has Callable $!cache;
    method !ensure(--> Nil) {
        return if $!cache.defined;
        $!calls++;
        $!cache = -> $x { $x * 2 };
        Nil
    }
    method twice($x) { self!ensure; $!cache($x) }
}

my $l = Lazy.new;
is $l.twice(3), 6, 'first call runs the whole body';
is $l.twice(4), 8, 'later calls return from the guard';
is $l.twice(5), 10, 'and keep returning from it';
is $l.calls, 1, 'the body past the guard ran once';

class Pick {
    has $.fallback = 7;
    method pick($a) {
        return $a if $a > 10;
        return $!fallback if $a < 0;
        my $t = $a * 3;
        $t + 1
    }
}
my $p = Pick.new;
is $p.pick(20), 20, 'first guard returns its value';
is $p.pick(-1), 7, 'second guard returns an attribute';
is $p.pick(2), 7, 'neither guard: the frame runs the body';
is (^30).map({ $p.pick($_) }).sum, (^30).map({ $_ > 10 ?? $_ !! $_ * 3 + 1 }).sum,
    'mixed guard outcomes in a loop';

class Wrapper {
    has &.code;
    method ok(--> Nil) { return if &!code.defined; die 'no code' }
}
lives-ok { Wrapper.new(code => -> { 1 }).ok for ^20 }, 'a code attribute is defined';
dies-ok { Wrapper.new.ok }, 'an absent code attribute falls through to the body';

class Leave {
    has @.log;
    method m($x) {
        LEAVE @!log.push('left');
        return 1 if $x;
        2
    }
}
my $lv = Leave.new;
$lv.m(True) for ^10;
is $lv.log.elems, 10, 'a LEAVE phaser runs on every guard return';

class Sub-Guard {
    method m($x) { return 'small' if $x < 5; 'big' }
}
my $sg = Sub-Guard.new;
is (^10).map({ $sg.m($_) }).join(','), 'small,small,small,small,small,big,big,big,big,big',
    'a guard that bails often keeps its answers';
