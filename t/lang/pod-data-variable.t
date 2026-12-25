use v6;
use Test;
use lib 't/lib';
use PodDataBlocks;

# `$=data` holds the `=data` blocks of the unit: an object that is an Array of
# their texts and a Hash of the ones with a `:key`.

plan 25;

is $=data.^name, 'Hashray', 'the class';
is $=data.^mro.map(*.^name).join(' '), 'Hashray Any Mu', 'its MRO';
ok $=data.defined, 'it is defined';
is $=data[0], 'one line', '=data';
is $=data[1], "a para\nsecond", '=for data';
is $=data[2], "foo bar\n  B<baz>\n\nqux", '=begin data, as written';
is $=data[3], "  indented\n less", 'the margin is the directive\'s';
is $=data[4], '', 'an empty block';
is $=data.Array.elems, 5, 'the nested block and the keyed one are not among them';
is-deeply (.chars for $=data), (8, 13, 21, 16, 0), 'for iterates it';
is-deeply $=data.map(*.lines.elems).List, (1, 2, 4, 2, 0), '.map';
is "a: $=data[0]", 'a: one line', 'in a string';
ok $=data[0]:exists, ':exists';
nok $=data<none>:exists, ':exists of a key';
is $=data.Hash.elems, 1, 'one block has a key';

sub in-a-sub { $=data[0] }
is in-a-sub(), 'one line', 'in a routine';
ok $=data === $=data, 'one object for the unit';

is module-data()[0], 'in the module', 'a module reads its own';
is module-data().Array.elems, 1, 'and only its own';

is EVAL("\$=data.raku\n\n=data in the EVAL\n"),
    'Hashray.new(Hash => {}, Array => ["in the EVAL"])', 'an EVAL has its own';
is EVAL('$=data.raku'), 'Hashray.new(Hash => {}, Array => [])', 'without a block';
dies-ok { EVAL('$=data = 3') }, 'it takes no assignment';

for '$=foo', '@=data', '%=pod' -> $var {
    throws-like { EVAL("say $var") }, Exception, message => /"RakuDoc variable $var NYI"/,
        "$var is refused";
}

=data one line

=for data
a para
second

=begin data
foo bar
  B<baz>

qux
=end data

    =begin data
      indented
     less
    =end data

=begin data
=end data

=begin data :key<k>
with a key
=end data

=begin pod
=data nested
=end pod
