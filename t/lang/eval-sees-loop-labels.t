use Test;

# A label is a term of the scope its statement stands in, and an `EVAL` sees
# the names of the code around it (#25161).

plan 17;

L: for 1 {
    is EVAL('L.name'), 'L', 'a label of the loop around the EVAL';
    is EVAL('L.^name'), 'Label', 'it is a Label';
    my $label = L;
    ok EVAL('$label === L'), 'the object the code around the EVAL has';
    is EVAL('EVAL "L.name"'), 'L', 'an EVAL in an EVAL sees it';
    is EVAL('sub name { L.name }; name'), 'L', 'so does a routine of the EVAL';
    is EVAL('my \L = 3; L'), 3, 'a term of the EVAL hides it';
    is EVAL('class L { }; L.new.^name'), 'L', 'and a type of it';
    is ::('L').name, 'L', 'a symbolic lookup finds it';
    throws-like 'L.no-such-method', X::Method::NotFound, 'so does a text throws-like evaluates';
}
is EVAL('L.name'), 'L', 'the label stands in the scope of its loop';
is EVAL('LATER.name'), 'LATER', 'from its beginning on';
LATER: for 1 { }

{
    INNER: for 1 { }
}
throws-like 'INNER.name', X::Undeclared::Symbols, 'a label of another block is not seen';

sub outer() { EVAL 'L.name' }
is outer(), 'L', 'a routine reaches the label around it';

sub count() {
    my $count = 0;
    OUT: for ^3 {
        for ^3 { $count++; EVAL 'OUT.next' }
    }
    $count
}
is count(), 3, 'a label of a routine leaves its loop from an EVAL';

sub stop() {
    my $count = 0;
    OUT: while True { loop { $count++; EVAL 'last OUT' } }
    $count
}
is stop(), 1, '`last LABEL` in an EVAL still does';

class C {
    method name { M: for 1 { return EVAL 'M.name' } }
}
is C.name, 'M', 'a label of a method';

nok 'L: for 1 { EVAL "1" }'.AST.gist.contains('VarDeclaration'), 'the tree of the code has no such name';
