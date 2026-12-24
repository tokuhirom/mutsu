use Test;

# The element a method call on an autovivified entry is made on stays the
# entry's own container while the arguments run (#23426, #23428, #23429).
plan 5;

class Store {
    has %.pages;
    has @.rows;
    method add($id, $title) {
        %!pages{$id}<title> = $title;
        my $n = 1;
        %!pages{$id}<list>.push: $($n);
        %!pages{$id}<list>.push: $($n + 1);
    }
    method row($i, $v) { @!rows[$i].push: $($v) }
}

my $store = Store.new;
lives-ok { $store.add('a', 'x') }, 'push onto a missing key of an attribute hash';
is-deeply $store.pages<a><list>, [1, 2], 'the pushed values are there';
is $store.pages<a><title>, 'x', 'beside the key assigned before';
$store.row(1, 7);
is $store.rows[1], [7], 'push onto a missing array element';

my %h;
%h<k><l>.push: $(%h.elems);
is %h<k><l>.elems, 1, 'an argument that reads the same hash';
