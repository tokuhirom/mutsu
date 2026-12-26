# `$=pod` names the documented declaration itself, whatever undocumented
# declarations stand around it.
use Test;

plan 9;

multi pick(Int $a) { "int" }
#| the second candidate
multi pick(Str $a) { "str" }
multi pick(Num $a) { "num" }

sub plain($a) { $a }

#| documented sub
sub noted(
    Int $x, #= the x
    Str $y
) { }

class Shop {
    has $.size;
    #| what it is called
    has $.name;
    method sell($a) { }
    #| buys one
    method buy(Int $n) { $n }
}

is $=pod.elems, 5, 'one entry per documented declaration';
my @w = $=pod.map(*.WHEREFORE);

is @w[0].signature.params[0].type.^name, 'Str', 'the documented multi candidate, not its first';
is @w[0].name, 'pick', 'and its name';
is @w[1].name, 'noted', 'a documented sub among undocumented ones';
is @w[2].^name, 'Parameter', 'a documented parameter';
is @w[2].name, '$x', 'and its name';
is @w[3].name, '$!name', 'a documented attribute';
is @w[4].name, 'buy', 'a documented method';
is ~$=pod[4].contents, 'buys one', 'with its text';
