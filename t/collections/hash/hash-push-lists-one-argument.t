use Test;

# `Hash.push` and `Hash.append` take `+values`: one argument is listed unless
# it is an item, several are the elements themselves (#23096).

plan 17;

sub warned(&code) {
    my @w;
    code();
    CONTROL { when CX::Warn { @w.push: .message; .resume } }
    @w
}
sub pushed(|c) { my %h; %h.push(|c); %h }

is-deeply pushed((a => 1, b => 2)), { a => 1, b => 2 }, 'a list of pairs';
is-deeply pushed([a => 1, b => 2]), { a => 1, b => 2 }, 'an array of pairs';
is-deeply pushed((a => 1, b => 2).map({ $_ })), { a => 1, b => 2 }, 'a Seq of pairs';
is-deeply pushed({ a => 1 }), { a => 1 }, 'a hash';
is-deeply pushed(1..4), { 1 => 2, 3 => 4 }, 'a Range';
is-deeply pushed('a', (1, 2)), { a => (1, 2) }, 'a key and a value';
is-deeply pushed('a', 1, (b => 2)), { a => 1, b => 2 }, 'a key, a value and a pair';
is-deeply pushed(('a', 1), ('b', 2)), { 'a 1' => ('b', 2) }, 'several lists are keys and values';
my %x = a => 1;
my %y = b => 2;
is-deeply pushed(%x, %y), { "a\t1" => { b => 2 } }, 'several hashes too';

for push => (my $list = (a => 1, b => 2)), append => (my $hash = { a => 1 }) {
    my %h;
    my $item := .value;
    my $method = .key;
    is-deeply warned({ %h."$method"($item<>.item) }), ["Trailing item in Hash.$method"], "$method of an item warns";
    is %h.elems, 0, '... and drops it';
}
my $seq = (a => 1, b => 2).map({ $_ });
my %s;
is-deeply warned({ %s.push($seq) }), ['Trailing item in Hash.push'], 'an itemized Seq is one element';
is-deeply $seq.List, (a => 1, b => 2), '... and is not read';
my Int %t;
%t.push((a => 1, b => 2));
is-deeply %t.sort.List, (a => 1, b => 2), 'a typed hash lists its argument';
my %k{Int};
%k.push(1, 2, 3, 4);
is-deeply %k{1, 3}, (2, 4), 'an object hash keeps its keys';
