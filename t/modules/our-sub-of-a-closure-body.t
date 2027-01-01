use Test;

# An `our sub` outlives the block that declares it, whatever runs the block,
# and keeps the variables and the routines beside it.

plan 21;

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
