use Test;

plan 9;

sub store(\slot) { slot = 'written' }
sub through-list(\source) { for source.list { store($_) } }

my @values = 1, 2;
through-list(@values);
is-deeply @values, ['written', 'written'], 'a sigilless parameter list aliases its array elements';

my @topics = 3, 4;
sub write-topics(\source) { for source.list { $_ = 'topic' } }
write-topics(@topics);
is-deeply @topics, ['topic', 'topic'], 'the implicit topic also writes through the unnamed array';

my @rw_values = 8, 9;
sub rw-list(\source) { for source.list -> $item is rw { $item = 'rw' } }
rw-list(@rw_values);
is-deeply @rw_values, ['rw', 'rw'], 'an rw loop parameter binds the unnamed array cells';

my %hash = a => 1, b => 2;
for %hash { store(.value) }
is-deeply %hash, {a => 'written', b => 'written'}, 'a hash iteration pair passes its value container';

my %other = a => 3;
for %other -> $pair { store($pair.value) }
is-deeply %other, {a => 'written'}, 'a named pair passes the same value container';

sub rw-store($slot is rw) { $slot = 'rw' }
my %rw_hash = a => 4;
for %rw_hash { rw-store(.value) }
is-deeply %rw_hash, {a => 'rw'}, 'an is rw callee receives the hash pair value container';

my $scalar = 5;
my $pair = a => $scalar;
store($pair.value);
is $scalar, 'written', 'a pair built from a variable retains that variable container';

my $plain = a => 6;
throws-like { store($plain.value) }, X::Assignment::RO,
    'a pair built from a literal does not acquire a writable container';

my $list = (7, 8).List;
throws-like { for $list.list { store($_) } }, X::Assignment::RO,
    'an immutable List does not acquire array element containers';
