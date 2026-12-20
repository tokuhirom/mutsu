use Test;

# A `$` parameter with `is copy` gets a fresh Scalar holding the argument's
# value: an Array or Hash argument is the same object, so mutating it through
# the parameter reaches the caller. Only an `@`/`%` copy owns a fresh
# aggregate. Subs already did this; methods (both the named and the
# positional fast binders) copied the aggregate (#22954).

plan 9;

class C {
    method named(:$k is copy) { $k.push(9) if $k ~~ Array; $k }
    method named-hash(:$k is copy) { $k<z> = 9; $k }
    method positional($k is copy) { $k.push(9); $k }
    method typed(Array $k is copy) { $k.push(9); $k }
    method reassign($k is copy) { $k = 5; $k }
    method array-copy(@k is copy) { @k.push(9); @k }
    method named-array-copy(:@k is copy) { @k.push(9); @k }
    method fresh-default($k is copy = []) { $k.push(9); $k.elems }
}

my @a = 1, 2;
is C.named(:k(@a)).raku, '$[1, 2, 9]', 'named $ copy holds the argument Array';
is @a.raku, '[1, 2, 9]', '...and the push reaches the caller';

my %h = a => 1;
C.named-hash(:k(%h));
is %h.raku, '{:a(1), :z(9)}', 'named $ copy of a Hash reaches the caller';

my @b = 1, 2;
C.positional(@b) for ^3;
is @b.raku, '[1, 2, 9, 9, 9]', 'positional $ copy shares the Array';

my @c = 1, 2;
C.typed(@c);
is @c.raku, '[1, 2, 9]', 'a typed $ copy shares the Array too';

my $v = [1];
C.reassign($v);
is $v.raku, '$[1]', 'assigning to the copy leaves the caller alone';

my @d = 1, 2;
C.array-copy(@d);
C.named-array-copy(:k(@d));
is @d.raku, '[1, 2]', 'an @ copy still owns a fresh Array';

is C.fresh-default, 1, 'a [] default is fresh on the first call';
is C.fresh-default, 1, '...and on the next one';
