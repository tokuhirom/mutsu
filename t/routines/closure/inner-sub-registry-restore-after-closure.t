use Test;

# A routine declared in a routine body is lexical to the call: once the call
# returns, a name lookup from outside does not find it, even when the call
# made a closure that names none of the body's routines (#20997). A closure
# that does name one keeps calling it after the call. Checked against rakudo.

plan 8;

sub wraps { sub wp { 'wp' }; &wp.wrap(-> |c { callsame }); 1 }
wraps();
nok ::('&wp').defined, 'a .wrap wrapper does not keep the inner sub registered';

sub maps { sub wr { 2 }; my @a = (1, 2).map({ $_ * 2 }); @a }
is-deeply maps(), [2, 4], 'the routine runs';
nok ::('&wr').defined, 'a .map block does not keep the inner sub registered';

class K { method m { sub ws { 3 }; [1].map({ $_ }); ws() } }
is K.m, 3, 'the method runs';
nok ::('&ws').defined, 'nor in a method';

sub returns-closure { sub wq { 'wq' }; my $x = { wq() }; $x }
is returns-closure()(), 'wq', 'a returned closure still calls the inner sub';

sub via-inner { sub x1 { 'x1' }; sub y1 { -> { x1() } }; y1() }
is via-inner()(), 'x1', 'a closure made by a sibling inner sub still calls it';

my $later;
sub side-channel {
    sub cb($v) { $v * 2 }
    my $s = Supplier.new;
    $s.Supply.tap(-> $v { $later = cb($v) });
    $s
}
side-channel().emit(21);
is $later, 42, 'a closure handed to .tap still calls the inner sub after the call';
