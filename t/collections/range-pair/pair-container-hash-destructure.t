use Test;

# A Pair built from `key => $var` aliases `$var`'s Scalar container. Its
# `.Hash` must copy the value out (the new Hash has its own element
# containers), and multi dispatch over a destructuring sub-signature must look
# through an element held in such a container, as the binder does (#19776,
# CSS::Module's calc `type` multi).

plan 9;

{
    my $v = 1;
    my $p = a => $v;
    my $h = $p.Hash;
    $h<a> = 5;
    is $v, 1, 'assigning to a Pair.Hash element leaves the source variable alone';
    is $h<a>, 5, 'the new Hash element took the assignment';
}

{
    my %k = a => 1;
    my $h = %k.pairs.head.Hash;
    $h<a> = 5;
    is-deeply %k, {a => 1}, 'Hash element Pair .Hash does not write back into the Hash';
}

{
    my %ast = :ident<calc>;
    my $w = %ast;
    my $hh = (func => $w).Hash;
    is $hh<func>.VAR.^name, 'Scalar', 'an aggregate from a Pair value is itemized in the new Hash';

    sub one(% (:%func! (:ident($)!))) { 'one' }
    multi sub two(% (:%func! (:ident($)!))) { 'two' }
    multi sub two(%) { 'other' }
    multi sub three(% (:$func! (:ident($)!))) { 'three' }
    multi sub three(%) { 'other' }
    is one($hh), 'one', 'a single sub binds the nested destructure';
    is two($hh), 'two', 'multi dispatch matches a nested %-destructure through the container';
    is three($hh), 'three', 'multi dispatch matches a nested $-destructure through the container';
}

{
    multi sub type( % ( :%func! ( :ident($)! where 'calc', :@expr! )) ) { "calc:" ~ @expr.elems }
    multi sub type( %tk ) { 'tk' }

    my %ast = :expr([{:pt(2)},]);
    %ast ,= :ident<calc>;
    my ($key, $value) = (func => %ast).kv;
    my @terms;
    @terms.push: $key => $value;
    my @l = [ @terms.map: *.Hash ];
    is type(@l[0]), 'calc:1', 'where-constrained nested destructure dispatches (element)';
    is type(|@l), 'calc:1', 'where-constrained nested destructure dispatches (slip)';
}
