use Test;

# A routine's `state` slots are filled from the persisted store at frame
# entry; only a not yet initialized one is seeded from the env by name
# (#7573). Every shape below must keep its value across calls exactly as
# before, on both the zero-parameter fast path and the named path.

plan 8;

my $x = 5;
sub shadowing { state $x; $x++; $x }
is (shadowing() xx 3).join(','), '1,2,3',
    'a state variable shadowing an outer one starts undefined';

sub anon-store { $ = 42 }
is (anon-store() xx 2).join(','), '42,42', 'an anonymous state store returns its value';

sub anon-count { $++ }
is (anon-count() xx 3).join(','), '0,1,2', 'an anonymous state counter persists';

sub recursive($n) { state $c = 0; $c++; recursive($n - 1) if $n > 0; $c }
is recursive(3), 4, 'a recursive routine shares its state across frames';
is recursive(0), 5, '...and keeps it for the next call';

sub arr { state @a; @a.push(1); @a.elems }
is (arr() xx 3).join(','), '1,2,3', 'a state array persists';

sub closure-write { state $s = 10; my $c = { $s++ }; $c(); $s }
is (closure-write() xx 3).join(','), '11,12,13', 'a closure write reaches the state store';

{
    sub in-block() { state $z = 0; ++$z }
    is (in-block() xx 3).join(','), '1,2,3', 'a block-scoped sub keeps its state';
}
