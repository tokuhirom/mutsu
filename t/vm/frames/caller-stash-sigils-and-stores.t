use Test;

# `CALLER::<@x>` and `CALLER::<%x>` find arrays and hashes, a store checks what
# it writes as a read does, and `CALLERS::<$x>` sees the scopes around the
# calling routine (#23341).

plan 16;

my @d is dynamic = 1, 2;
my %d is dynamic = a => 1;
sub read-array { CALLER::<@d> }
is-deeply read-array(), [1, 2], 'an array';
sub hash { CALLER::<%d> }
is-deeply hash(), {a => 1}, 'a hash';
sub arrays { CALLERS::<@d> }
is-deeply arrays(), [1, 2], 'an array through CALLERS::';
sub hashes { CALLERS::<%d> }
is-deeply hashes(), {a => 1}, 'a hash through CALLERS::';
sub pushes { CALLER::<@d>.push: 3 }
pushes;
is-deeply @d, [1, 2, 3], 'a method changes the array itself';
sub element { CALLER::<@d>[0] = 9 }
element;
is-deeply @d, [9, 2, 3], 'so does an element store';

sub plain-array { CALLER::<@plain> }
throws-like { my @plain = 1; @plain.push: 2; plain-array() }, X::Caller::NotDynamic,
    symbol => '@plain', 'an array that is not dynamic';

my $s is dynamic = 1;
my $n = 1;
sub store { CALLER::<$s> = 5 }
is store(), 5, 'a store answers the value';
is $s, 5, 'and reaches the variable';
sub store-plain { CALLER::<$n> = 5 }
throws-like { my $n = 1; $n++; store-plain() }, X::Caller::NotDynamic, symbol => '$n',
    'a store into a variable that is not dynamic';
sub through { store() }
throws-like { through() }, Exception, message => /'immutable Nil'/,
    'a store into a name the caller does not declare';
is $s, 5, 'which leaves the variable further out alone';
sub symbolic { $CALLER::nosuch = 5 }
throws-like { symbolic() }, Exception, message => /'immutable Nil'/, '$CALLER::nosuch = 5';

sub callers { CALLERS::<$s> // 'none' }
sub between { callers() }
is callers(), 5, 'CALLERS:: finds a variable of the caller';
is between(), 5, 'and one of a scope around the caller';
sub callers-plain { CALLERS::<$n> // 'none' }
sub between-plain { callers-plain() }
is between-plain(), 1, 'which need not be dynamic';
