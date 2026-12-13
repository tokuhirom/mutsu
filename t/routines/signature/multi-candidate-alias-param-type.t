use Test;
use lib 't/lib';

# A multi candidate's parameter type spelled through a `constant` alias
# (upstream NativeCall's `my constant CArray = NativeCall::Types::CArray`
# with `multi sub postcircumfix:<[ ]>(CArray:D \array, $pos)`) names the
# aliased type, settled where the candidate is declared.

plan 11;

{
    use MultiAliasParamType;

    is probe(Thing.new(:v(1))), 'thing 1', 'aliased candidate picked';
    is probe(42), 'int', 'sibling candidate still dispatches';
    is probe('a string'), 'other', 'other values fall through';
    is probe(Thing), 'other', 'definiteness smiley kept through the alias';
    is (^3).map({ probe(Thing.new(:v($_))) }).join(','), 'thing 0,thing 1,thing 2',
        'repeated calls keep dispatching to the aliased candidate';
    is take(Thing.new), 'take ok', 'plain sub takes the aliased type';
    my $other = 'x';
    dies-ok { take($other) }, 'plain sub rejects another type';
    is &probe.candidates.grep(*.signature.params[0].type.^name eq 'MultiAliasParamType::Types::Thing').elems,
        1, 'candidate signature reports the aliased type';
}

{
    # The importer's own alias does not change what the candidate accepts.
    use MultiAliasParamType :DEFAULT;
    my constant Gadget = Str;
    is probe(MultiAliasParamType::Types::Thing.new(:v(7))), 'thing 7',
        'dispatch independent of the caller scope';
}

{
    # A native type's name is not an alias of its boxed type.
    multi nat(num $x) { 'num' }
    multi nat(Num $x) { 'Num' }
    multi nat(str $x) { 'str' }
    multi nat(Str $x) { 'Str' }
    my num $n = 1e0;
    my str $s = 'x';
    is nat($n) ~ nat(2e0), 'numNum', 'native num candidate kept apart from Num';
    is nat($s) ~ nat('y'), 'strStr', 'native str candidate kept apart from Str';
}
