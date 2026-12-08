use Test;

# The container an `is raw` routine returns numifies as its value: a
# non-numeric string in it fails, as it does in a variable (#20497).

plan 9;

my $t = 'x';
sub g() is raw { $t }

throws-like { g() + 1 }, X::Str::Numeric, 'an infix arithmetic operator';
throws-like { g() * 2 }, X::Str::Numeric, 'another infix operator';
throws-like { +g() }, X::Str::Numeric, 'prefix +';
throws-like { g().Numeric }, X::Str::Numeric, '.Numeric (already failed)';

my $n = 4;
sub s() is raw { $n }
is s() + 1, 5, 'a number in the container';
is +s(), 4, 'prefix + on a number';

my @a = 1, 2, 3;
sub r() is raw { @a }
is +r(), 3, 'an array numifies to its element count';

my $p = Proxy.new(FETCH => { '7' }, STORE => -> $, $ { });
sub q() is raw { $p }
is q() + 1, 8, 'a Proxy is fetched';

sub rw() is rw { $n }
rw() += 1;
is $n, 5, 'a compound assignment through an rw routine';
