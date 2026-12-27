use Test;

# `&name` read inside routines that run many times: each read has to give the
# routine the name means there and then.

sub plain($a) { $a + 1 }
sub other($a) { $a * 10 }
sub refer() { &plain }
sub apply(&f, $v) { f($v) }
sub by-default($v, &f = &plain) { f($v) }

for ^3 {
    is refer()(4), 5, "a routine read by name runs ($_)";
    is apply(&plain, 1), 2, "it runs as an argument ($_)";
    is by-default(2), 3, "it runs as a default ($_)";
    is by-default(2, &other), 20, "an argument wins over the default ($_)";
}
is (1, 2, 3).map(&plain).join(','), '2,3,4', 'as the callback of .map';
is refer().name, 'plain', 'it knows its name';
ok refer() === &plain, 'two reads are the same routine';
is refer().WHICH, &plain.WHICH, 'with the same identity';
is refer().signature.raku, &other.signature.raku, 'and its signature';

# .wrap
{
    my $handle = &plain.wrap(-> $a { callsame() + 100 });
    is refer()(4), 105, 'a wrapped routine read by name is wrapped';
    is apply(&plain, 4), 105, 'also as an argument';
    is by-default(4), 105, 'also as a default';
    &plain.unwrap($handle);
    is refer()(4), 5, 'and unwrapped again';
    is by-default(4), 5, 'also as a default';
}

# A block's own routine of the same name.
sub twice() { 'outer' }
sub outer-twice() { &twice }
{
    is outer-twice()(), 'outer', 'before the block';
}
{
    sub twice() { 'inner' }
    sub inner-twice() { &twice }
    for ^2 {
        is &twice(), 'inner', 'the block reads its own';
        is inner-twice()(), 'inner', 'and a routine declared in it';
        is outer-twice()(), 'outer', 'a routine outside keeps its own';
    }
}
is (&twice)(), 'outer', 'after the block';

# A parameter or variable of the same name.
sub shadow-parameter(&plain) { &plain }
sub shadow-variable() { my &plain = &other; &plain }
for ^2 {
    is shadow-parameter(&other)(3), 30, 'a parameter shadows the routine';
    is shadow-variable()(3), 30, 'a variable shadows the routine';
    is refer()(3), 4, 'only where it is declared';
}

# A caller's variable of the same name is not seen.
sub with-own() { my &plain = &other; refer()(3) }
is with-own(), 4, 'a caller\'s variable does not shadow it';
is with-own(), 4, 'nor on the second call';

# Routines that do close over something.
my $count = 0;
sub counting() { $count++; $count }
sub read-counting() { &counting }
read-counting()() for ^3;
is $count, 3, 'a routine that writes a variable of the file';
sub make($n) {
    my sub nested() { $n }
    &nested
}
is (make(1), make(2), make(3)).map({ $_() }).join(','), '1,2,3',
    'a nested routine closes over its call';

my @declared;
for 1 .. 3 {
    sub again() { 5 }
    @declared.push: &again;
}
is @declared.map({ $_() }).join(','), '5,5,5', 'a routine declared in a loop';

# State belongs to the routine.
sub stateful() { state $n = 0; ++$n }
sub read-stateful() { &stateful }
is (read-stateful()(), read-stateful()(), stateful()).join(','), '1,2,3',
    'reads share one state';

# A role mixed into the routine.
role Tagged { has $.tag is rw = 'tag' }
sub tagged() { 1 }
sub read-tagged() { &tagged }
nok read-tagged() ~~ Tagged, 'no role yet';
trait_mod:<is>(&tagged, :tagged) if False;
&tagged does Tagged;
ok read-tagged() ~~ Tagged, 'a role mixed in is seen by later reads';

# Methods, dynamic variables and the caller's scope.
sub read-dynamic() { $*LEVEL }
sub get-dynamic() { &read-dynamic }
for 1 .. 3 -> $level {
    my $*LEVEL = $level;
    is get-dynamic()(), $level, "a dynamic variable is the caller's ($level)";
}
class Holder {
    method take() { &plain }
    method run($v) { $v.map(&plain).sum }
}
is Holder.new.take()(1), 2, 'read in a method';
is Holder.new.run([1, 2]), 5, 'and passed on there';

# multi and proto.
multi sub many(Int $) { 'int' }
multi sub many(Str $) { 'str' }
sub read-many() { &many }
for ^2 {
    is read-many()(1), 'int', 'a multi dispatches on Int';
    is read-many()('a'), 'str', 'and on Str';
}

# A name a module exports.
is (1, 2).map(&is-deeply.WHAT.^name eq 'Sub' ?? &plain !! &other).join(','), '2,3',
    'next to an imported routine';

# EVAL.
is EVAL('&plain')(1), 2, 'read in EVAL';
is EVAL('sub plain($a) { "eval $a" }; (&plain)(1)'), 'eval 1', 'EVAL declares its own';
is refer()(1), 2, 'and the outer one stays';

# Other threads.
is (await (^4).map({ start { refer()($_) } })).sort.join(','), '1,2,3,4', 'read in threads';

# What the reading routine was given does not reach the routine read.
sub reads-with-arguments { my $seen = @_.elems; &plain }
is reads-with-arguments(1, 2, 3)(4), 5, 'read next to arguments in @_';
sub own-arguments { @_.join('-') }
sub read-own-arguments { @_.elems; &own-arguments }
is read-own-arguments(7, 8)(1, 2), '1-2', 'a routine with @_ gets its own';
is read-own-arguments(9)(), '', 'and none when called without';
sub own-match($s) { $s ~~ /\d+/; ~$/ }
sub read-own-match() { 'abc' ~~ /b/; my &m = &own-match; (m('x12'), ~$/).join(',') }
is read-own-match(), '12,b', 'each routine has its own $/';
is read-own-match(), '12,b', 'also the second time';

# A routine that calls a code variable of the file.
my &hook = -> { 'first' };
sub calls-hook() { hook() }
sub read-calls-hook() { &calls-hook }
is read-calls-hook()(), 'first', 'a routine that calls a code variable';
&hook = -> { 'second' };
is read-calls-hook()(), 'second', 'sees its new value';

done-testing;
