use Test;

# `$obj.a[…] = v` and `$obj.a{…} = v` are told apart whatever the index is
# (#23496).

plan 14;

class P { has @.a is rw; has %.h is rw; has $.x is rw }

my $p = P.new;
throws-like { $p.a{1} = 5 }, Exception, message => /'Array does not support associative indexing'/,
    'a literal key into an Array attribute';
my $k = 1;
throws-like { $p.a{$k} = 5 }, Exception, message => /'Array does not support associative indexing'/,
    'a computed key into an Array attribute';
is-deeply $p.a, [], '... stores nothing';
throws-like { $p.h[1] = 5 }, X::OutOfRange, 'a position other than 0 of a Hash attribute';
throws-like { $p.h[0] = 5 }, X::Hash::Store::OddNumber, 'position 0 assigns the Hash';
$p.h[0] = (a => 1);
is-deeply $p.h, {a => 1}, '... with what is assigned';
$p.h{1} = 2;
is $p.h{1}, 2, 'an integer key of a Hash attribute';
$p.a[$k] = 3;
is-deeply $p.a, [Any, 3], 'a computed position of an Array attribute';

$p.x{1} = 5;
is-deeply $p.x, {1 => 5}, 'an undefined attribute becomes a Hash under {1}';
$p.x = Any;
$p.x[1] = 5;
is-deeply $p.x, [Any, 5], '... and an Array under [1]';
$p.x = {a => 1};
$p.x[0] = 5;
is $p.x, 5, 'position 0 of a Hash in a scalar attribute is the attribute';

my @log;
class Q {
    method ASSIGN-KEY($k, $v) { @log.push: "key $k $v" }
    method ASSIGN-POS($k, $v) { @log.push: "pos $k $v" }
}
class R { has $.q = Q.new }
my $r = R.new;
$r.q{1} = 5;
is @log.tail, 'key 1 5', '{1} calls ASSIGN-KEY';
$r.q[1] = 6;
is @log.tail, 'pos 1 6', '[1] calls ASSIGN-POS';
$r.q<a> = 7;
is @log.tail, 'key a 7', '<a> calls ASSIGN-KEY';
