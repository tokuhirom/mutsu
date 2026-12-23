use Test;

plan 35;

# A list held in a `$` container is one index or key, whether it is a plain
# List or one that a `.map` still backs.
for 'List', { (2, 3) }, 'List of a .map', { (1, 2).map(* + 1).List },
    'cached .map', { (1, 2).map(* + 1).cache } -> $what, &make {
    my $l = make();
    my %h;
    %h{$l} = 1;
    is-deeply %h, { '2 3' => 1 }, "$what: a hash store is one key";
    ok %h{$l}:exists, "$what: :exists";
    is-deeply (%h{$l}:kv), ($(2, 3), 1), "$what: :kv answers the key as written";
    is (%h{$l}:p).raku, '(2, 3) => 1', "$what: :p pairs the key itself";
    %h{$l}:delete;
    is %h.elems, 0, "$what: :delete";

    my %o{Any};
    %o{$l} = 5;
    is %o{$l}, 5, "$what: an object hash finds the same object";

    my %n;
    %n<a>{$l} = 1;
    is %n<a>.keys, '2 3', "$what: a nested hash store is one key";
    %n<a><b>{$l} = 1;
    is %n<a><b>.keys, '2 3', "$what: a deeper hash store is one key";

    my @a = 5, 6, 7;
    is @a[$l], 7, "$what: an array read uses the element count";
    @a[$l] = 9;
    is-deeply @a, [5, 6, 9], "$what: an array store too";
    my @n = [5, 6, 7],;
    @n[0][$l] = 9;
    is-deeply @n[0], [5, 6, 9], "$what: a nested array store too";
}

my @l = 2, 3;
my %s;
%s<a>{@l} = 1, 2;
is-deeply %s<a>, { 2 => 1, 3 => 2 }, 'an array is still a slice';
my %k = 5 => 1;
is-deeply (%k{5}:kv), (5, 1), ':kv keeps an Int key an Int';
