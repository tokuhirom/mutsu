use Test;

# A sub reads the constant of the scope it is declared in, also while a block
# that calls it has a variable of the same name.

plan 18;

constant $x = 5;
{ my $x = 1; is read-x(), 5, 'a scalar constant'; is $x, 1, 'the variable of the block' }
sub read-x { $x }

constant @a = 5, 6;
{ my @a = 1; is-deeply read-a(), (5, 6), 'an array constant' }
sub read-a { @a }

constant %h = a => 5;
{ my %h = b => 1; is read-h(), 5, 'a hash constant' }
sub read-h { %h<a> }

{ my $x = 1; is interpolated(), '5', 'in a string' }
sub interpolated { "$x" }

{ my $x = 1; is in-closure(), 5, 'in a closure' }
sub in-closure { my $read = { $x }; $read() }

{ my $x = 1; is in-eval(), 5, 'in an EVAL' }
sub in-eval { EVAL '$x' }

{ my $x = 1; is in-multi(), 5, 'in a multi' }
multi in-multi { $x }

sub inner-of-routine {
    constant $z = 5;
    my $seen;
    { my $z = 1; $seen = inner() }
    sub inner { $z }
    $seen
}
is inner-of-routine(), 5, 'in a routine';
is inner-of-routine(), 5, 'and in its next call';

# The other way round: the constant hides a variable that the sub writes.
my $v = 1;
{ constant $v = 5; write-v() }
sub write-v { $v = 3 }
is $v, 3, 'a sub writes its own variable';
{ my constant $v = 5; add-v() }
sub add-v { $v++ }
is $v, 4, 'also with an increment';

# And a sub cannot write the constant itself.
constant $w = 5;
sub write-w { $w = 3 }
sub hides-w { my $w = 1; $w = 2; $w }
is hides-w(), 2, 'a variable that hides the constant can be written';
dies-ok { write-w() }, 'the constant cannot';
dies-ok { my $w = 1; write-w() }, 'nor from where it is hidden';

# A program that ends in a constant answers its value.
is EVAL('constant $m = 4;'), 4, 'an EVAL that ends in a scalar constant';
is EVAL('constant m = 5; constant $m = 4;'), 4, 'beside a constant without a sigil';
is EVAL('constant $m = 5; constant m = 4;'), 4, 'and the other way round';
