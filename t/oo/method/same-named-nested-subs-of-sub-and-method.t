use Test;

# A sub nested in a routine of the file and one of the same name nested in a
# method each read the variables of their own routine. On the general call the
# second one got those of the first: its frame was recorded under the package
# of the caller, not under the class that declares it. A slurpy with a `where`
# clause takes that call; MUTSU_CALL_FRAME=full does for every sub.

plan 7;

sub of-sub($d) { my sub p(*@r where { True }) { "sub $d" }; p() }
class C {
    method m($d) { my sub p(*@r where { True }) { "method $d" }; p() }
    method typed(int $d) { sub p(*@r where { True }) { { my $c = { $d }; $c() } }; p() }
    method write() {
        my $a = 1;
        my sub set($v, *@r where { True }) { $a = $v }
        set(4);
        $a
    }
}
class D { method m($d) { my sub p(*@r where { True }) { "other $d" }; p() } }

is of-sub(2), 'sub 2', 'a sub nested in a sub';
is C.m(7), 'method 7', 'one of the same name nested in a method';
is C.typed(8), 8, '... that reads a native parameter in a closure';
is D.m(9), 'other 9', '... and in a method of another class';
is of-sub(3), 'sub 3', 'the first one again';

sub write-in-sub() {
    my $a = 1;
    my sub set($v, *@r where { True }) { $a = $v }
    set(5);
    $a
}
is write-in-sub(), 5, 'a nested sub writes the variable of its sub';
is C.write, 4, '... and one of the same name that of its method';
