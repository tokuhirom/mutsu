use Test;

# An `our sub` in a `do`, `try`, `given` or `with` block of a package body reads
# and writes the block's variable, also through a closure it makes, and not the
# file's variable of the name.

plan 21;

my $z = 100;
my @z = 5, 6;

module A1 { do { my $z = 11; our sub f { (-> { $z = 9 })(); $z } } }
is A1::f(), 9, 'a closure in a sub of a do block assigns';
is $z, 100, '... and leaves the variable of the file alone';

module A2 { try { my $z = 11; our sub f { my &c = { $z = 9 }; c(); $z } } }
is A2::f(), 9, 'a named closure in a sub of a try block assigns';
is $z, 100, '... and leaves the variable of the file alone';

package A3 { given 7 { my $z = 11; our sub f { await start { $z = 9 }; $z } } }
is A3::f(), 9, 'a start block in a sub of a given block assigns';
is $z, 100, '... and leaves the variable of the file alone';

module A4 { with 7 { my $z = 11; our sub f { (-> { $z += 5 })(); $z } } }
is (A4::f(), A4::f()), (16, 21), 'a compound assignment in a sub of a with block';
is $z, 100, '... leaves the variable of the file alone';

module A5 { do { my $z = 11; our sub f { .() for { $z++ }, { $z = $z * 2 }; $z } } }
is (A5::f(), A5::f()), (24, 50), 'two closures share the variable';
is $z, 100, '... and leave the variable of the file alone';

module A6 { do if 1 { my @z = 1, 2; our sub f { (-> { @z = 9, 8 })(); @z } } }
is-deeply A6::f(), [9, 8], 'a closure assigns the array of a do if block';
is-deeply @z, [5, 6], '... and leaves the array of the file alone';

module A7 { given 7 { my @z = 1, 2; our sub f { (-> { @z.push: 9 })(); @z } } }
is-deeply A7::f(), [1, 2, 9], 'a closure pushes to the array of a given block';
is-deeply @z, [5, 6], '... and leaves the array of the file alone';

module A8 { given 7 { state $z = 11; our sub f { (-> { $z = 9 })(); $z } } }
is A8::f(), 9, 'a closure assigns a state variable';
is $z, 100, '... and leaves the variable of the file alone';

module A9 {
    do {
        my $z = 11;
        our sub set($n) { (-> { $z = $n })() }
        our sub get { $z }
    }
}
A9::set(4);
is A9::get(), 4, 'another sub of the block sees the new value';
is $z, 100, '... and the file does not';

module B1 { try { my $z = 11; our sub f { (-> { (-> { $z = 9 })() })(); $z } } }
is B1::f(), 9, 'a closure in a closure assigns';
is $z, 100, '... and leaves the variable of the file alone';

module B2 { my $z = 1; do { my $z = 11; our sub f { (-> { $z = 9 })(); $z } }; our sub g { $z } }
is (B2::f(), B2::g()), (9, 1), 'the variable of the module is another one';
