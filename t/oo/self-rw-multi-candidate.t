use Test;

plan 4;

class Receiver {
    multi method choose($value is rw) { 'rw' }
    multi method choose($value)       { 'ro' }

    method pass-self { self.choose(self) }
    method pass-variable {
        my $value = self;
        self.choose($value)
    }
}

my $receiver = Receiver.new;
is $receiver.pass-self, 'ro', 'self selects the readonly multi method';
is $receiver.pass-variable, 'rw', 'a writable variable still selects the rw method';

multi infix:<self-pick>($left, $right is rw) { 'rw' }
multi infix:<self-pick>($left, $right)       { 'ro' }

class Operand {
    method pass-self { 1 self-pick self }
    method pass-variable {
        my $value = self;
        1 self-pick $value
    }
}

my $operand = Operand.new;
is $operand.pass-self, 'ro', 'self selects the readonly infix candidate';
is $operand.pass-variable, 'rw', 'a writable variable still selects the rw infix candidate';
