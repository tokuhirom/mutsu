use Test;

# A code object between braces is the key of an object hash, a QuantHash or an
# object with its own `AT-KEY`. It was called instead, with the element count
# or with 0, and its result was the key (#24405). Only `[...]` calls it.

plan 34;

my $f = -> { die 'called' };
my $g = -> $x { die 'called' };

{
    my %h{Any};
    %h{$f} = 1;
    is %h{$f}, 1, 'a read finds what the store filed';
    ok %h.keys[0] === $f, 'the key is the code object';
    ok %h{$f}:exists, ':exists';
    nok %h{$g}:exists, 'another code object is another key';
    ok %h{$f}:k === $f, ':k';
    is %h{$f}:v, 1, ':v';
    is (%h{$f}:p).value, 1, ':p';
    is (%h{$f}:kv).elems, 2, ':kv';
    %h{$f}++;
    %h{$f} += 4;
    is %h{$f}, 6, '++ and +=';
    %h{$f, $g} = 7, 8;
    is-deeply %h{$g, $f}, (8, 7), 'a slice';
    is %h{%h.keys}.sort, (7, 8), 'a slice by the keys';
    is %h{$f}:delete, 7, ':delete';
    is %h.elems, 1, 'the entry is gone';
}

{
    my %h{Any};
    %h{$f}[2] = 4;
    is %h{$f}.elems, 3, 'an array below the key';
    %h{$g}<a><b> = 5;
    is %h{$g}<a><b>, 5, 'a path below the key';
    ok %h{$g}:exists, 'the path starts at the code object';
    my \bound = %h{&f1};
    bound = 6;
    is %h{&f1}, 6, 'a write through a bound missing element';
    my sub f1 { die 'called' }
    my sub set($a is rw) { $a = 9 }
    set(%h{&f1});
    is %h{&f1}, 9, 'a write through an rw parameter';
    %h{$f} := my $z;
    $z = 3;
    is %h{$f}, 3, 'a bound element';
}

{
    my %h{Any};
    %h.ASSIGN-KEY($f, 3);
    is %h.AT-KEY($f), 3, 'ASSIGN-KEY and AT-KEY';
    is %h{$f}, 3, 'and the subscript';
    my $r = %h;
    is $r{$f}, 3, 'through a scalar';
    $r{$f}:delete;
    is $r.elems, 0, ':delete through a scalar';
}

{
    my Int %h{Code};
    %h{$f} = 2;
    is %h{$f}, 2, 'a key type of Code';
    my %i{Int};
    throws-like { %i{$f} }, X::TypeCheck::Binding, 'a key type the code object is not: read';
    throws-like { %i{$f} = 1 }, X::TypeCheck::Binding, 'and store';
    is %i.elems, 0, 'nothing was stored';
}

{
    my $s = SetHash.new;
    $s{$f} = True;
    ok $s{$f}, 'SetHash';
    my class C { has %.h{Any} }
    my $c = C.new;
    $c.h{$f} = 3;
    is $c.h{$f}, 3, 'an attribute';
}

{
    my class K {
        method AT-KEY($k) { $k.^name }
        method EXISTS-KEY($k) { $k ~~ Code }
    }
    is K.new{$f}, 'Block', 'AT-KEY gets the code object';
    ok K.new{$f}:exists, 'EXISTS-KEY gets the code object';
}

{
    my %h = a => [1, 2, 3];
    is %h<a>[*-1], 3, '[*-1] still counts from the end';
    %h<a>[*-1]++;
    %h<z>[*-0] = 1;
    is-deeply %h<a>, [1, 2, 4], 'a store too';
    is-deeply %h<z>, [1], 'and into a new array';
}
