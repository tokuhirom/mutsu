use Test;

# An `EVAL` in a sub means the variables around the sub, never those of a
# block that calls it.

plan 36;

my $q = "file";
sub file-read { EVAL q/$q/ }
{
    my $q = "caller";
    is file-read(), "file", 'an EVAL in a sub of the file reads the variable of the file';
}

my $n = 1;
sub file-step { EVAL q/$n++; $n/ }
{
    my $n = 50;
    is file-step(), 2, '... steps it';
    is $n, 50, '... and leaves the variable of the calling block alone';
}
is $n, 2, '... which the file then sees';

{
    my $q = "block";
    my $n = 1;
    my @l = 1, 2;
    my %h = a => 1;
    sub read-it   { EVAL q/$q/ }
    sub step-it   { EVAL q/$n++; $n/ }
    sub add-it    { EVAL q/$n += 10; $n/ }
    sub assign-it { EVAL q/$n = 3; $n/ }
    sub push-it   { EVAL q/@l.push: 3; @l.elems/ }
    sub look-up   { EVAL q/%h<a>/ }
    sub in-if     { if 1 { EVAL q/$q/ } }
    {
        my $q = "caller";
        my $n = 50;
        my @l = 9;
        my %h = a => 9;
        is read-it(), "block", 'a sub of a block: the variable of the block';
        is step-it(), 2, '... with ++';
        is add-it(), 12, '... with +=';
        is assign-it(), 3, '... with =';
        is push-it(), 3, '... an array';
        is look-up(), 1, '... a hash';
        is in-if(), "block", '... in an `if`';
        is-deeply ($n, @l.elems), (50, 1), '... and the calling block keeps its own';
    }
    is-deeply ($n, @l.List), (3, (1, 2, 3)), '... the writes are in the block of the sub';
}

sub outer {
    my $q = "routine";
    my $n = 1;
    sub read-it { EVAL q/$q/ }
    my sub step-it { EVAL q/$n++; $n/ }
    my @got;
    {
        my $q = "caller";
        my $n = 50;
        @got.push: read-it(), step-it(), $n;
    }
    (|@got, $n).List;
}
is-deeply outer(), ("routine", 2, 50, 2), 'a sub of a routine: the variables of the routine';
is-deeply outer(), ("routine", 2, 50, 2), '... of each call';

sub recursive($q) {
    my sub read-it { EVAL q/$q/ }
    $q > 2 ?? read-it() !! recursive($q + 1) ~ read-it();
}
is recursive(0), "3210", '... also of a recursive one';

sub own { my $q = "own"; EVAL q/$q/ }
sub parameter($q) { EVAL q/$q/ }
sub inner-block { { my $q = "inner"; EVAL q/$q/ } }
{
    my $q = "caller";
    is own(), "own", 'a variable of the sub itself is nearer';
    is parameter("given"), "given", '... and so is a parameter';
    is inner-block(), "inner", '... and one of a block in the sub';
}

my $m = 1;
sub in-closure { my $c = { EVAL q/$m++; $m/ }; $c() }
sub in-nested  { my $c = { my $d = { EVAL q/$m/ }; $d() }; $c() }
sub in-map     { (1, 2).map({ EVAL q/$m++; $m/ }).List }
sub in-start   { start { EVAL q/$m/ } }
sub own-of-closure { my $c = { my $m = 70; EVAL q/$m/ }; $c() }
{
    my $m = 50;
    is in-closure(), 2, 'an EVAL in a closure of the sub';
    is in-nested(), 2, '... in a closure of a closure';
    is-deeply in-map(), (3, 4), '... in the block of a `.map`';
    is await(in-start()), 4, '... in a `start`';
    is own-of-closure(), 70, '... where the closure has a variable of its own';
    is $m, 50, '... and the calling block keeps its own';
}
is $m, 4, '... the writes are in the file';

my $w = 1;
sub write-then-call { my &c = { $w }; EVAL q/$w = 5/; c() }
{
    my $w = 50;
    is write-then-call(), 5, 'a closure of the sub sees what the EVAL wrote';
    is $w, 50, '... and the calling block does not';
}
is $w, 5, '... the file does';

sub make { my $z = 1; my $c = { EVAL q/$z += 5; $z/ }; $c() for ^2; $z }
is make(), 11, 'a closure with an EVAL writes the variable of its own routine';

# An `our sub` of a method, which the class registers ahead.
class Holder {
    method early { my $z = 1; my $first = f1(); our sub f1 { $z }; $z = 2; ($first, f1()).List }
    method evals { my $z = 1; our sub f2 { EVAL q/$z++; $z/ }; for 70 -> $z { return f2(), $z } }
}
is-deeply Holder.early, (1, 2), 'an `our sub` called above its declaration in a method';
is-deeply Holder.early, (1, 2), '... a second time';
is-deeply Holder.evals, (2, 70), 'an EVAL in an `our sub` of a method';
is-deeply Holder.evals, (2, 70), '... a second time';

my @a = 80, 80;
{
    my @a = 1, 1;
    sub assign-all { EVAL q/@a = 7, 8/ }
    (1,).map({ assign-all() }).eager;
    is-deeply @a, [7, 8], 'an array assigned as a whole, in a sub that a `.map` calls';
}
is-deeply @a, [80, 80], '... and not the one of the file';
