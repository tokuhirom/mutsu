use Test;

# `.list` and `.eager` of an itemized array are the array itself, which a
# `for` runs over element by element. A method body is run several hundred
# times, past the point where it is compiled.

plan 15;

class Store {
    has %!entries;
    has $.held is rw;
    method add($id, @items) { %!entries{$id} = @items.Array; $!held = @items.Array }
    method deleted($id) {
        my @seen;
        for (%!entries{$id}:delete).list -> $item { @seen.push($item) }
        @seen.join(',')
    }
    method deleted-topic($id) {
        my $n = 0;
        for (%!entries{$id}:delete).list { $n += $_ }
        $n
    }
    method deleted-kv($id) {
        my @seen;
        for (%!entries{$id}:delete).list.kv -> $k, $v { @seen.push("$k=$v") }
        @seen.join(',')
    }
    method deleted-eager($id) {
        my $n = 0;
        for (%!entries{$id}:delete).eager -> $item { $n++ }
        $n
    }
    method element($id) {
        my $n = 0;
        for %!entries{$id}.list -> $item { $n++ }
        $n
    }
    method attribute() {
        my $n = 0;
        for $!held.list -> $item { $n++ }
        $n
    }
    method argument($x) {
        my $n = 0;
        for ($x // 1).list -> $item { $n++ }
        $n
    }
    method written($id) {
        for (%!entries{$id} // []).list <-> $item { $item += 10 }
        %!entries{$id}.join(',')
    }
}

my $store = Store.new;
sub answers(&call) {
    my %seen;
    for ^400 -> $i {
        $store.add($i, [4, 5, 6]);
        %seen{call($i)}++;
    }
    %seen.keys.sort.join(' | ')
}

is answers({ $store.deleted($_) }), '4,5,6', 'the .list of a deleted element, in a loop';
is answers({ $store.deleted-topic($_) }), '15', '... with the topic';
is answers({ $store.deleted-kv($_) }), '0=4,1=5,2=6', '... and its .kv';
is answers({ $store.deleted-eager($_) }), '3', 'the .eager of a deleted element';
is answers({ $store.element($_) }), '3', 'the .list of an element';
is answers({ $store.attribute }), '3', 'the .list of an attribute';
is answers({ $store.argument([1, 2]) }), '2', 'the .list of an argument';
is answers({ $store.written($_) }), '14,15,16', 'a loop over .list writes the elements';

my $x = [1, 2];
is $x.eager.raku, '[1, 2]', '.eager of an array in a scalar is not itemized';
my $n = 0;
for $x.eager { $n++ }
is $n, 2, 'a loop over it takes each element';
my @copy = $x.eager;
is @copy.elems, 2, 'an array assigned from it has each element';
is (1, 2).item.eager.raku, '(1, 2)', '.eager of an itemized List';
my %h = a => [1, 2, 3];
is %h<a>.eager.raku, '[1, 2, 3]', '.eager of an element';
ok $x.eager =:= $x.eager || $x.eager.WHICH eq $x.WHICH, 'it is the same array';
$x.eager.push(3);
is $x.elems, 3, 'and a push to it is seen';
