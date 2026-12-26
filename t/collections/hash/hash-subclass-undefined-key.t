use v6;
use Test;

# An undefined key of a string-keyed hash is the key "", with a warning, also
# for an instance of an `is Hash` class and under the subscript adverbs.

plan 13;

sub warnings(&code) {
    my $count = 0;
    code();
    CONTROL { when CX::Warn { $count++; .resume } }
    $count;
}

class H is Hash { }

{
    my $h = H.new;
    is warnings({ $h{Any} = 1; Nil }), 1, 'a store under a type object warns once';
    is-deeply $h.keys.List, ("",), 'and names the entry ""';
    my $read;
    is warnings({ $read = $h{Any} }), 1, 'so does a read that finds it';
    is $read, 1, 'which finds the entry';
    quietly $h{Any}:delete;
    is $h.elems, 0, ':delete takes the entry away';
}

{
    my %h = "" => 1;
    my $pair;
    is warnings({ $pair = %h{Any}:p }), 2, ':p looks an entry up twice';
    is-deeply $pair.value, 1, ':p finds the entry ""';
    ok $pair.key === Any, 'under the key that was written';
    is-deeply (quietly %h{Any}:v), 1, ':v finds it too';
    is-deeply (quietly %h{Any}:kv).List, (Any, 1), 'and :kv';
}

{
    my %h;
    my $none;
    is warnings({ $none = %h{Any}:p }), 1, ':p of an absent entry warns once';
    is-deeply $none, (), 'and is empty';
    is-deeply (quietly %h{Any}:!exists), True, ':!exists of an absent entry';
}
