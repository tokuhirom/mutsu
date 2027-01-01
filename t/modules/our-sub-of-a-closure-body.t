use Test;

# An `our sub` outlives the block that declares it, whatever runs the block,
# and keeps the variables and the routines beside it.

plan 65;

module ByBlock {
    { my $z = 14; my sub h { $z }; our sub in-map { h() ~ $z } }
    (1,).map({ my $z = 15; our sub of-map { $z } }).eager;
    my $code = { my $z = 16; my sub h { $z }; our sub of-closure { h() } };
    $code();
    await start { my $z = 17; our sub of-start { $z } };
    Thread.start({ my $z = 18; our sub of-thread { $z } }).finish;
}
is ByBlock::in-map(), '1414', 'a block of a module';
is ByBlock::of-map(), 15, 'the block of a map';
is ByBlock::of-closure(), 16, 'a closure in a variable';
is ByBlock::of-start(), 17, 'a start block';
is ByBlock::of-thread(), 18, 'a thread';

module AtBegin {
    BEGIN { my $z = 14; our sub scalar { $z } }
    BEGIN { my $z = 15; my sub h { $z }; our sub sibling { h() } }
    BEGIN { { my $z = 16; our sub nested { $z } } }
    BEGIN { my $z = 1; our sub counts { $z++ } }
}
is AtBegin::scalar(), 14, 'a BEGIN of a module';
is AtBegin::sibling(), 15, 'with a routine beside it';
is AtBegin::nested(), 16, 'a block in a BEGIN';
is (AtBegin::counts(), AtBegin::counts()), (1, 2), 'the variable is kept between calls';

# The unit's own blocks: programs of their own.
sub prints($code, $expected, $name) {
    is run($*EXECUTABLE, '-e', $code, :out).out.slurp(:close), $expected, $name;
}
prints 'BEGIN { my $z = 14; our sub f { $z } }; my $z = 3; print &OUR::f()', '14',
    'a BEGIN of the file';
prints 'BEGIN { my $z = 14; my sub h { $z }; our sub f { h() ~ $z } }; print &OUR::f()', '1414',
    'with a routine beside it';
prints 'BEGIN { my @z = 14; our sub f { @z } }; print &OUR::f()', '14', 'an array';
prints '{ my $z = 14; my sub h { $z }; our sub f { h() ~ $z } }; print &OUR::f()', '1414',
    'a block of the file';
prints 'for 1..2 { my $j = $_; my sub h { $j }; our sub f { h() } }; print &OUR::f()', '2',
    'a for of the file';

# A sub in a routine of a class, where the class has a variable of the name.
class WithVariable {
    my $x = 'class';
    our sub by-sub($x) { my $c = { my sub h { $x }; h() }; [~] $c(), $c(), $c(), $c() }
    our sub by-map($x) { [~] (1, 2, 3).map({ my sub h { $x }; h() }) }
    our sub by-block($x) { my sub h { { $x }() }; [~] h(), h(), h() }
    our sub changed($x is copy) { my $c = { my sub h { $x }; h() }; my $r = $c() ~ $c() ~ $c(); $x = 'z'; $r ~ $c() }
    method by-block-of-method($x) { my sub h { { $x }() }; [~] h(), h(), h() }
    method by-closure($x) { my sub h { my $c = { $x }; $c }; h() }
    method by-start($x) { my sub h { start { $x } }; [~] await h(), h(), h() }
}
is WithVariable::by-sub('a'), 'aaaa', 'a sub in a closure';
is WithVariable::by-map('a'), 'aaa', 'in the block of a map';
is WithVariable::by-block('a') ~ WithVariable::by-block('b'), 'aaabbb', 'a closure in a sub';
is WithVariable::changed('a'), 'aaaz', 'a variable that changes';
is WithVariable.by-block-of-method('a'), 'aaa', 'in a method';
is WithVariable.by-closure('a')() ~ WithVariable.by-closure('b')(), 'ab', 'a closure that is returned';
is WithVariable.by-start('a'), 'aaa', 'a start block in a sub';

# A variable of the block that the class or the file has too, a code variable
# and a sub of the block itself.
prints 'INIT { my &h = { "v" }; our sub f { h() } }; print GLOBAL::f()', 'v', 'a code variable of an INIT';
prints 'BEGIN { my &h = { "v" }; our sub f { h() } }; print GLOBAL::f()', 'v', 'of a BEGIN';
prints '{ my &h = { "v" }; our sub f { h() } }; print GLOBAL::f()', 'v', 'of a block';
prints 'INIT { state $x = "B"; my sub h { $x }; our sub f { h() } }; print GLOBAL::f()', 'B',
    'a state variable of an INIT';
prints 'class P { my @x = 1, 2; await start { my @x = 3, 4; our sub f { @x = 8, 9; @x } } }; print P::f()',
    '8 9', 'an array that the class has too, in a thread';
prints 'class P { my @x = 1, 2; await start { my @x = 3, 4; our sub f { @x } } }; print P::f()', '3 4',
    'which is read';
prints 'class P { my $x = 1; await start { my $x = 3; our sub f { $x = 8; $x } } }; print P::f()', '8',
    'a scalar';
prints 'class P { my @x = 1, 2; my $c = { my @x = 3, 4; our sub f { @x = 8, 9; @x } }; $c() }; print P::f()',
    '8 9', 'in a closure';
prints 'class P { my @x = 1; my $c = { my @x = 2; our sub g { @x.push(7); my &k = { @x.push(8) }; k(); @x } }; $c() }; print P::g()',
    '2 7 8', 'and written by a closure of the sub';
prints 'my &c = { s(); my $a; my $was = $a; $a = 1; sub s { $a = 4 }; $was }; print c(), c()', '44',
    'a sub before the declaration of its variable';
prints 'sub w { my $z = 3; class C { { our sub g { (-> { $z })() }; our $z = 7 } }; C::g() }; print w(), w(), w()',
    '777', 'an our variable of the block in a routine';
prints 'class P { my &c = { s(); my $a; my $was = $a; $a = 1; sub s { $a = 4 }; $was }; print c(), c() }', '44',
    'such a sub in a class';
prints 'class P { my $c = { my &h = { "v" }; our sub f { h() } }; $c() }; print P::f()', 'v',
    'a code variable in a class';

# The same in the body of a module.
prints 'module P { my @x = 1, 2; await start { my @x = 3, 4; our sub f { @x = 8, 9; @x } } }; print P::f()',
    '8 9', 'an array that the module has too, in a thread';
prints 'module P { my @x = 1, 2; await start { my @x = 3, 4; our sub f { @x } } }; print P::f()', '3 4',
    'which is read';
prints 'module P { my %x = a => 1; await start { my %x = b => 1; our sub f { %x = (q => 9); %x<q> } } }; print P::f()',
    '9', 'a hash';
prints 'module P { my $x = 1; await start { my $x = 2; our sub f { $x = 8; $x }; f() } }; print P::f()', '8',
    'a scalar, after a call in the thread';
prints 'module P { my @x = 1, 2; eager (1..2).hyper.map({ my @x = 3, 4; our sub f { @x = 8, 9; @x } }) }; print P::f()',
    '8 9', 'in the block of a hyper';
prints 'module P { my @x = 1, 2; our sub g { @x }; await start { my @x = 3, 4; our sub f { @x = 8, 9; g() ~ "|" ~ @x } } }; print P::f()',
    '1 2|8 9', 'beside a sub that means the array of the module';

# The block of a map, with a closure in the sub that writes.
my $in-map = 'my $x = "T"; my $k = { $x }; package P { my $x; (^1).map: { { my $x = "B"; our sub f { ';
prints $in-map ~ '{ $x = "c" }(); $x } } }; }; print P::f(), P::f(), $x', 'ccT', 'an assignment';
prints $in-map ~ '{ $x ~= "c" }(); $x } } }; }; print P::f(), P::f(), $x', 'cccT', 'an append';
prints $in-map ~ '(1,).map({ $x = "c" }).eager; $x } } }; }; print P::f(), P::f(), $x', 'ccT', 'in a map in the sub';

# A block that never ran: its variables are there, empty.
sub unreached($block, $calls, $expected, $name) {
    prints 'my $x = "T"; package P { my $x = "P"; my $c = ' ~ $block ~ ' }; ' ~ $calls ~ '; print $x', $expected, $name;
}
unreached '{ my $x = "B"; our sub f { $x } }', 'print P::f().raku', 'AnyT', 'a read';
unreached '{ my $x = "B"; our sub f { { $x }() } }', 'print P::f().raku', 'AnyT', 'a read in a closure';
unreached '{ my $x = "B"; our sub f { $x = "c"; $x } }; our sub g { $x }', 'print P::f(), P::g()', 'cPT', 'a write';
unreached '{ my $x = "B"; our sub f { { $x ~= "c" }(); $x } }', 'print P::f(), P::f()', 'cccT', 'which stays';
unreached '{ my $x = "B"; our sub f { { $x = "c" }(); $x ~= "d" } }; our sub r { $c() }',
    'print P::f(); P::r(); print P::f()', 'cdcdT', 'and a call of the block later';
unreached '{ my $x = "B"; our sub f { $x } }; our sub r { $c() }',
    'print P::f().raku; P::r(); print P::f()', 'AnyBT', 'a read before and after it runs';
unreached '{ my $x = 1; our sub f { $x++; g() }; our sub g { $x } }', 'print P::f(), P::g()', '11T',
    'two subs of the block';
unreached '{ my Int $x = 1; our sub f { $x } }', 'print P::f().raku', 'IntT', 'a typed variable';
unreached '{ my $x = 1; our sub f { $x := 5; $x } }', 'print P::f(), P::f()', '55T', 'bound in the sub';
unreached '{ my $x = 1; our sub f { EVAL q[$x] } }', 'print P::f().raku', 'AnyT', 'read by an EVAL';
unreached '{ my $x = 1; our sub f { my $x = 5; $x } }', 'print P::f()', '5T', "the sub's own";
unreached '{ our sub f { $x }; my $x = 1 }', 'print P::f().raku', 'AnyT', 'declared after the sub';
unreached '-> $x { our sub f { $x } }; our sub r { $c(5) }', 'print P::f().raku; P::r(); print P::f()', 'Any5T',
    'a parameter';
unreached '{ my @x = 3; our sub f { @x.push: 4; +@x } }', 'print P::f(), P::f()', '12T', 'an array';
unreached '{ my %x = a => 1; our sub f { %x<d> = 4; +%x } }', 'print P::f()', '1T', 'a hash';
prints 'my $x = "T"; package P { my $x = "P"; for ^0 -> $x { our sub f { $x } } }; print P::f().raku, $x', 'AnyT',
    'a loop without a turn';
prints 'my $x = "T"; package P { my $x = "P"; sub n { my $x = "B"; our sub f { $x = 7; $x } } }; print P::f(), $x',
    '7T', 'a sub that is not called';
prints 'module P { my $x = "P"; my $c = { my $x = "B"; sub f is export { $x = 2; $x } }; sub g is export { $x } }; import P; print f(), g()',
    '2P', 'an exported sub';
unreached '{ my $x = 1; our sub f { $x } }; our sub r { await start $c() }',
    'print P::f().raku; P::r(); print P::f()', 'Any1T', 'a block that a thread runs later';
unreached '{ my $x = 1; our sub f { $x = 2; $x } }; await start $c()', 'print P::f()', '2T', 'a block that a thread runs';

# An `our sub` of a block elsewhere says nothing about the variables of other
# subs, whatever their callers name their parameters.
{
    sub to-w($z is rw) { $z = 'w' }
    sub rw-in() { my $x = 1; my sub g { to-w($x) }; my sub h($x) { callframe; g }; h(3); $x }
    is rw-in(), 'w', 'an `is rw` argument beside an `our sub` of a block';
    sub subst-in() { my $x = 'ab'; my sub g { $x ~~ s/a/c/ }; my sub h($x) { callframe; g }; h(5); $x }
    is subst-in(), 'cb', 's/// beside one';
}
