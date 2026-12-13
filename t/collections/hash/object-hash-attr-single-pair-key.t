use Test;

# A single Pair handed to an object-hash attribute keeps its key object,
# as `my %h{Int} = 500 => "x"` does (#21995).

plan 7;

class C {
    has %.docs{Int};
    has %.plain;
}

my $c = C.new(docs => (500 => "x.html"));
is $c.docs{500}, "x.html", 'Int key found after single-Pair init';
is $c.docs.keys[0].^name, 'Int', 'the stored key is an Int';
is $c.docs.raku, '(my Any %{Int} = 500 => "x.html")', '.raku shows the Int key';

my $d = C.new(docs => (404 => "a", 500 => "b"));
is $d.docs{404}, "a", 'a list of Pairs still works';

my $e = C.new(plain => (5 => "five"));
is $e.plain<5>, "five", 'a plain % attribute stringifies the key';
is $e.plain.keys[0].^name, 'Str', 'plain hash key is a Str';

class D {
    has %.docs{Int};
    multi method new(%docs, |args) { self.bless(:%docs, |args) }
}
is D.new(500 => "y").docs{500}, "y", 'Pair bound to a %-parameter, then blessed';
