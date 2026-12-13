use Test;

# `cas` on an element of an attribute array or hash writes the attribute
# (Prometheus::Client's histogram counts its buckets with
# `cas @!buckets[$i], -> $v { $v + 1 }`).

plan 4;

class C {
    has Int @.b = 0, 0;
    has %.h = a => 1;
    method bump-b($i) { cas @!b[$i], -> $v { $v + 1 } }
    method bump-h($k) { cas %!h{$k}, -> $v { $v + 10 } }
}
my $c = C.new;
is $c.bump-b(1), 1, 'cas returns the new value';
$c.bump-b(1);
is-deeply $c.b, Array[Int].new(0, 2), 'the attribute array element is written';
$c.bump-h('a');
is $c.h<a>, 11, 'the attribute hash element is written';
my @plain = 0, 0; cas @plain[0], -> $v { $v + 5 };
is @plain[0], 5, 'a lexical array element still works';
