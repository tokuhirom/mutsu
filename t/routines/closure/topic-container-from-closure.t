use Test;

# A block that ends in $_ hands out the container of the topic around it,
# whichever frame calls it (#24646).

plan 9;

sub result(&code) { code() }

is result({ my $x = 5; given $x { my $cb = -> { $_ }; $cb()++ }; $x }), 6,
    'a ++ through the block writes the variable of given';
is result({ my $x = 5; given $x { my $cb = -> { $_ }; my $r := $cb(); $r = 7; $_ + $x } }), 14,
    'a bound result is the topic and the variable';
is result({ my $x = 5; with $x { my $cb = -> { $_ }; $cb()++ }; $x }), 6, 'with';

sub in-a-sub() {
    my $x = 5;
    given $x {
        my $cb = -> { $_ };
        my $outer = -> { $cb()++ };
        $outer();
        $cb() += 10;
        return $_, $x;
    }
}
is in-a-sub(), (16, 16), 'in a sub, called by another block';

sub twice() {
    my $x = 1;
    given $x {
        my $cb = -> { $_ };
        $_ = 2;
        my $before = $cb();
        $cb() = 3;
        return $before, $_, $x;
    }
}
is twice(), (2, 3, 3), 'an assignment to $_ and one through the block';

class A {
    method m() { my $x = 5; given $x { my $cb = -> { $_ }; $cb()++ }; $x }
}
is A.m, 6, 'in a method';

# The block is called from a frame that has another variable of that name.
sub call-it(&cb) { my $x = 100; given $x { cb() = 9 }; $x }
{
    my $x = 1;
    given $x { is call-it(-> { $_ }), 100, 'the variable of the caller is not written' }
    is $x, 9, '... and the one of the block is';
}

sub elements() { my @a = 5, 6; for @a { my $cb = -> { $_ }; $cb()++ }; @a }
is elements(), [6, 7], 'an element of a loop';
