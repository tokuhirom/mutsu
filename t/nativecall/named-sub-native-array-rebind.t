use Test;
use nqp;

plan 4;

sub method-push() {
    my str @out;
    my str @other;
    sub add(--> Nil) { @out.push('r') }
    add();
    @other.push('o');
    @out := @other;
    add();
    @other.join(',')
}
is method-push(), 'o,r', 'nested sub writes the declaring routine\'s rebound native array';

sub nqp-push() {
    my str @out;
    my str @other;
    sub add(--> Nil) { nqp::push_s(@out, 'r') }
    add();
    @other.push('o');
    @out := @other;
    add();
    @other.join(',')
}
is nqp-push(), 'o,r', 'nqp push sees the native array rebind';

sub plain-array() {
    my @out;
    my @other;
    sub add(--> Nil) { @out.push('r') }
    add();
    @other.push('o');
    @out := @other;
    add();
    @other.join(',')
}
is plain-array(), 'o,r', 'object arrays retain their rebind behavior';

sub repeated-rebind() {
    my str @out;
    my str @first;
    my str @second;
    sub add(str $value --> Nil) { @out.push($value) }
    @out := @first;
    add('a');
    @out := @second;
    add('b');
    (@first.join(','), @second.join(','))
}
is-deeply repeated-rebind(), ('a', 'b'), 'each call follows the latest binding';
