use v6;
use Test;

# `Mu.bless` allocates the object and calls its `POPULATE(%attrinit)` (#25110).
# Every row was run on Rakudo 2026.11.

plan 41;

{
    my @seen;
    class Seen { has $.x; method POPULATE(|c) { @seen.push(c.raku); callsame } }
    is Seen.new(x => 5).x, 5, 'callsame builds the object';
    is Seen.bless(x => 6).x, 6, 'and so for bless';
    is-deeply @seen, ['\({:x(5)})', '\({:x(6)})'], 'it gets one hash';
}
{
    class Own { has $.x; method POPULATE(%h) { $!x = 123; self } }
    is Own.new(x => 5).x, 123, 'the build is left to the method';
    class Answer { has $.x; method POPULATE(%h) { 42 } }
    is-deeply Answer.new(x => 5), 42, 'what it answers is what new answers';
    class NoDefault { has $.x = 7; method POPULATE(%h) { self } }
    is-deeply NoDefault.new.x, Any, 'no initializer runs without the build';
    class Dies { method POPULATE(%h) { die 'no' } }
    throws-like { Dies.new }, X::AdHoc, message => 'no', 'an exception gets through';
    class Fails { method POPULATE(%h) { fail 'no' } }
    my $r = Fails.new;
    isa-ok $r, Failure, 'a failure is the answer';
    $r.so;
}

# What the method stores before the build.
{
    class Before { has $.x = 7; has $.y = $!x + 1; method POPULATE(%h) { $!x = 9; callsame } }
    is Before.new.raku, 'Before.new(x => 9, y => 10)', 'an initializer leaves it alone';
    is Before.new(x => 1).x, 1, 'an argument does not';
    class Priv { has $!l; has $.x; method POPULATE(|) { $!l = 9; callsame }; method l { $!l } }
    is Priv.new(x => 5).l, 9, 'a private attribute keeps it';
    class Req { has $.x is required; method POPULATE(%h) { $!x = 3; callsame } }
    is Req.new.x, 3, 'it meets `is required`';
    class ReqNot { has $.x is required; method POPULATE(%h) { callsame } }
    throws-like { ReqNot.new }, X::Attribute::Required, 'which is checked by the build';
    class Arr { has @.x = 1, 2; method POPULATE(%h) { @!x.push(9); callsame } }
    is-deeply Arr.new.x, [9], 'an array attribute';
    is-deeply Arr.new(x => [3]).x, [3], 'and with an argument';
    is-deeply Arr.new(x => (3, 4)).x, [3, 4], 'a list argument gives its items';
    class Hsh { has %.x = a => 1; method POPULATE(%h) { %!x<b> = 9; callsame } }
    is-deeply Hsh.new.x, {b => 9}, 'a hash attribute';
}

# BUILD and TWEAK.
{
    my @log;
    class Phases {
        has $.x;
        submethod BUILD(:$!x) { @log.push('B') }
        submethod TWEAK { @log.push('T'); $!x++ }
        method POPULATE(%h) { @log.push('p'); my \r = callsame; @log.push(r.x); r }
    }
    is Phases.new(x => 5).x, 6, 'BUILD and TWEAK run';
    is @log.join(' '), 'p B T 6', 'inside the build';
    class Tweaked { has $.x = 4; submethod BUILD { @log.push($!x) }; method POPULATE(%h) { $!x = 9; callsame } }
    @log = ();
    is Tweaked.new.x, 9, 'BUILD does not lose what was stored';
    is-deeply @log, [9], 'and sees it';
}

# The same object, and other arguments.
{
    class Same { has $.x is rw; method POPULATE(%h) { my \r = callsame; ok r === self, 'callsame answers self'; self.x++; self } }
    is Same.new(x => 1).x, 2, 'which can be changed after the build';
    class With { has $.x; method POPULATE(%h) { callwith({x => 8}) } }
    is With.new(x => 1).x, 8, 'callwith passes another hash';
    class Named { has $.x; method POPULATE(%h) { self.Mu::POPULATE(%h) } }
    is Named.new(x => 5).x, 5, 'Mu::POPULATE by name';
    class Custom { has $.x; method new($v) { self.bless(x => $v) }; method POPULATE(%h) { %h<x> ?? callsame() !! 0 } }
    is Custom.new(4).x, 4, 'through a `new` of its own';
    is Custom.new(0), 0, 'and its answer';
}

# Whose POPULATE.
{
    my @log;
    class Base { has $.x; method POPULATE(%h) { @log.push('Base'); callsame } }
    class Derived is Base { has $.y }
    is Derived.new(x => 5, y => 6).raku, 'Derived.new(y => 6, x => 5)', 'a subclass is built';
    is-deeply @log, [], 'without the inherited one: it has its own';
    class Both is Base { method POPULATE(%h) { @log.push('Both'); nextsame } }
    is Both.new(x => 2).x, 2, 'a user one in each class';
    is-deeply @log, [<Both Base>], 'the nearest first';
    @log = ();
    role R { method POPULATE(%h) { @log.push('R'); callsame } }
    class Does does R { has $.x }
    is Does.new(x => 1).x, 1, 'one from a role';
    is-deeply @log, ['R'], 'is the class\'s own';
    class Exc is Exception { has $.x; method message { "m$.x" }; method POPULATE(%h) { @log.push('E'); callsame } }
    is Exc.new(x => 1).message, 'm1', 'an exception';
    class Old { has $.x; method BUILDALL(|c) { @log.push('BUILDALL'); callsame } }
    is Old.new(x => 1).x, 1, 'BUILDALL is not called any more';
    is-deeply @log, [<R E>], 'nor logged';
}

# Several candidates.
{
    my @log;
    class Multi { has $.x; proto method POPULATE(|) { @log.push('proto'); {*} }; multi method POPULATE(%h) { $!x = %h<x>; self } }
    is Multi.new(x => 1).x, 1, 'a multi with a proto';
    is-deeply @log, ['proto'], 'whose body runs';
}

# Called by hand.
{
    my class C { has $.x = 7 }
    is C.CREATE.POPULATE({x => 4}).x, 4, 'on a CREATEd object';
    is C.CREATE.POPULATE({}).x, 7, 'with nothing given';
    my class Plain { has $.x }
    ok Plain.POPULATE({}) === Plain, 'a type object answers itself';
}

# vim: expandtab shiftwidth=4
