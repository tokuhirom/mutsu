use Test;

# `samewith`, `callwith` and a plain call hand a Seq on without reading it.
plan 4;

{
    multi f(Iterable:D \it) { it }
    multi f(Iterator:D \it) { samewith Seq.new(it) }
    my \s = (0, -2, -7, 5).iterator;
    my \n = f(s);
    s.pull-one;
    is-deeply n.List, (-2, -7, 5), 'samewith in a multi sub';
}
{
    multi f(Str $x, \it) { it }
    multi f(Int $x, \it) { samewith "a", it }
    my \s = (0, -2, -7, 5).iterator;
    my \n = f(1, Seq.new(s));
    s.pull-one;
    is-deeply n.List, (-2, -7, 5), 'samewith with a second argument';
}
{
    my class C {
        multi method f(Iterable:D \it) { it }
        multi method f(Iterator:D \it) { samewith Seq.new(it) }
    }
    my \s = (0, -2, -7, 5).iterator;
    my \n = C.f(s);
    s.pull-one;
    is-deeply n.List, (-2, -7, 5), 'samewith in a multi method';
}
{
    my \s = (0, -2, -7, 5).iterator;
    my \n = Seq.new(s).map(-> \v { v }).iterator but role { method z { 1 } };
    s.pull-one;
    is n.pull-one, -2, 'an iterator with a role mixed in reads the same source';
}
