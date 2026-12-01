use Test;

plan 2;

my $destroyed = 0;
class Owner {
    has $.callback is rw;
    submethod DESTROY { $destroyed++ }
}

for ^20 {
    my $owner = Owner.new;
    $owner.callback = sub { $owner };
}
$*VM.request-garbage-collection;
ok $destroyed >= 19, 'a closure capture cycle in a loop is reclaimed';

sub build-cycles() {
    for ^20 {
        my $owner = Owner.new;
        $owner.callback = sub { $owner };
    }
}
build-cycles();
$*VM.request-garbage-collection;
ok $destroyed >= 38, 'a closure capture cycle in a routine is reclaimed';
