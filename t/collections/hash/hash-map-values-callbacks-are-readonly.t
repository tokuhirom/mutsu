use Test;

# #19839: the `.values` of a `Map`, or of a hash that stores bare values (a
# slurpy `*%_`), are the values themselves, so a `.map` / `.grep` / `.first`
# callback over them cannot assign to its topic: rakudo dies with "Cannot
# assign to an immutable value". The `for` form is #19816's
# (hash-map-values-are-not-containers.t). An ordinary Hash's or Array's
# `.values` still hand the callback the element's own container.

plan 9;

my %map is Map = a => 1;

throws-like { %map.values.map({ $_ = 3 }).eager }, Exception,
    message => /'immutable value'/, '.map over a Map\'s values';
throws-like { my $v = %map.values; $v.map({ $_ = 3 }).eager }, Exception,
    message => /'immutable value'/, '... also through a variable holding the Seq';
throws-like { %map.values.grep({ $_ = 3; True }).eager }, Exception,
    message => /'immutable value'/, '.grep over a Map\'s values';
throws-like { %map.values.first({ $_ = 3; True }) }, Exception,
    message => /'immutable value'/, '.first over a Map\'s values';

{
    sub slurpy-map(*%_) { %_.values.map({ $_ = 5 }).eager }
    throws-like { slurpy-map(a => 1) }, Exception,
        message => /'immutable value'/, '.map over a slurpy hash\'s values';
}

{
    my %held is Map = a => [1];
    %held.values.map({ .push: 2 }).eager;
    is-deeply %held<a>, [1, 2], 'a container held as a Map value is still mutable';
}

is-deeply %map.values.map(* * 2).List, (2,), 'reading a Map\'s values is unaffected';

{
    my %h = a => 1;
    %h.values.map({ $_ = 3 }).eager;
    is %h<a>, 3, 'an ordinary Hash\'s .values.map still writes the hash';
    my @a = 1, 2;
    @a.values.first({ $_ = 9; True });
    is-deeply @a, [9, 2], '... and an Array\'s .values.first writes the array';
}
