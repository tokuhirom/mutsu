use Test;

# A construction calls `self.POPULATE(%attrinit)` on the allocated object, and
# what it answers is what `.new` answers. `Mu.POPULATE`, which a user method
# defers to, fills the object (#25110).

plan 8;

subtest 'the call' => {
    plan 7;
    my @got;
    my class C {
        has $.x;
        method POPULATE(|c) { @got.push(c); callsame }
    }
    is C.new(x => 5).x, 5, 'callsame builds the object';
    is-deeply @got.map(*.list.elems).List, (1,), 'one positional argument';
    is-deeply @got[0][0].Map, Map.new((x => 5)), 'the named arguments as a hash';
    is-deeply @got[0].hash.elems, 0, 'and none by name';
    is C.bless(x => 6).x, 6, 'bless does the same';
    is C.new.new(x => 7).x, 7, 'so does .new on an instance';
    is @got.elems, 4, 'once for each object';
}

subtest 'the object before and after' => {
    plan 10;
    my @log;
    my $tweaked;
    my class C {
        has $.x = 3;
        submethod BUILD { @log.push('BUILD') }
        submethod TWEAK { @log.push('TWEAK'); $tweaked = self }
        method POPULATE(%h) {
            @log.push($!x.raku);
            my $r = callsame;
            @log.push($!x);
            @log.push($r === self);
            $r
        }
    }
    my $c = C.new;
    is-deeply @log[0], 'Any', 'no attribute is initialized at first';
    is-deeply @log[1, 2].List, <BUILD TWEAK>, 'the submethods run in callsame';
    is-deeply @log[3], 3, 'then the default is there';
    ok @log[4], 'callsame answers the object';
    ok $c === $tweaked, 'which is the self of TWEAK';
    my class Reads { has @.x = 1, 2; has int $.n = 3; method POPULATE(%h) { my $seen = @!x.elems + $!n; callsame } }
    my $reads = Reads.new;
    is-deeply $reads.x, [1, 2], 'an array that was only read gets its initializer';
    is-deeply $reads.n, 3, 'so does a native attribute';
    my class Bare { has $.x = 7; method POPULATE(%h) { self } }
    is-deeply Bare.new(x => 1).x, Any, 'without callsame nothing is initialized';
    my class Required { has $.x is required; method POPULATE(%h) { self } }
    lives-ok { Required.new }, 'nor required';
    my class Deferring { has $.x is required; method POPULATE(%h) { callsame } }
    throws-like { Deferring.new }, X::Attribute::Required, 'callsame asks for a required attribute';
}

subtest 'what it writes' => {
    plan 6;
    my class Own { has $.x; method POPULATE(%h) { $!x = 123; self } }
    is Own.new(x => 5).x, 123, 'an attribute of its own';
    my class First { has $.x = 3; has $.y = 4; method POPULATE(%h) { $!x = 123; callsame } }
    is-deeply (.x, .y with First.new), (123, 4), 'an initializer does not replace it';
    is First.new(x => 1).x, 1, 'an argument does';
    my class Listed { has @.x; method POPULATE(%h) { @!x.push(1); callsame } }
    is-deeply Listed.new.x, [1], 'a pushed element stays';
    my class With { has $.x; method POPULATE(%h) { callwith({x => 9}) } }
    is With.new(x => 5).x, 9, 'callwith gives other arguments';
    my class Late { has $.x; method POPULATE(%h) { %h<x>:delete; callsame } }
    is-deeply Late.new(x => 5).x, Any, 'an entry it deletes is not seen';
}

subtest 'the hash' => {
    plan 2;
    my class Add { has $.x; has $.y; method POPULATE(%h) { %h<y> = 9; callsame } }
    is Add.new(x => 5).y, 9, 'an entry can be added';
    my class Kind { has $.x; method POPULATE(%h) { %h.^name } }
    is Kind.new, 'Hash', 'it is a Hash';
}

subtest 'what it answers' => {
    plan 4;
    my class Number { method POPULATE(%h) { 42 } }
    is-deeply Number.new, 42, 'is the answer of new';
    my class Nothing { method POPULATE(%h) { Nil } }
    is-deeply Nothing.new, Nil, 'Nil as well';
    my class Failing { method POPULATE(%h) { fail 'no' } }
    my $f = Failing.new;
    isa-ok $f, Failure, 'a Failure too';
    $f.so;
    my class Dying { method POPULATE(%h) { die 'no' } }
    throws-like { Dying.new }, X::AdHoc, message => 'no', 'an exception passes';
}

subtest 'whose it is' => {
    plan 5;
    my @log;
    my class P { has $.x; method POPULATE(%h) { @log.push('P'); callsame } }
    my class Child is P { has $.y }
    is Child.new(x => 1, y => 2).x, 1, 'a subclass has its own';
    is-deeply @log, [], '... and does not call that of the parent';
    my class Both is P { has $.y; method POPULATE(%h) { @log.push('Both'); callsame } }
    my $b = Both.new(x => 1, y => 2);
    is-deeply ($b.x, $b.y, |@log), (1, 2, 'Both', 'P'), 'one that defers reaches it';
    my role R { has $.z; method POPULATE(%h) { @log.push('R'); callsame } }
    my class Composed does R { }
    @log = ();
    is Composed.new(z => 3).z, 3, 'a role gives its own';
    is-deeply @log, ['R'], '... which runs';
}

subtest 'BUILDALL is not called by a construction' => {
    plan 3;
    my @log;
    my $self;
    my class C {
        has $.x;
        submethod TWEAK { $self = self }
        method BUILDALL(|c) { @log.push('BUILDALL'); callsame }
    }
    is C.new(x => 1).x, 1, 'the object is built';
    is-deeply @log, [], 'without it';
    my $c = C.CREATE;
    $c.BUILDALL(Empty, {x => 2});
    ok $c === $self, 'called by hand it builds the object it is called on';
}

subtest 'POPULATE called by hand' => {
    plan 2;
    my class C { has $.x; has $.y = 7 }
    my $c = C.CREATE;
    ok $c.POPULATE({x => 3}) === $c, 'answers the object';
    is-deeply ($c.x, $c.y), (3, 7), 'which is built';
}
