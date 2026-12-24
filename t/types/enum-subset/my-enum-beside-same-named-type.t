use Test;

# A `my enum` whose name another type has already is a type of its own: it
# neither replaces that type nor counts as it (#23541).

plan 37;

enum E <a b>;
enum Plain <pa pb pc>;
subset S of Int where 3;

sub takes(E $x) { $x.Str }
sub gives(--> E) { b }
sub hands($x --> E) { $x }
sub stores($x) { my E $y = $x; $y }
sub three(--> S) { 3 }
sub in-routine { my enum E <ony>; (E.enums.elems, ony ~~ E, E(0), takes(b)) }

{
    my enum E <c d>;
    is E.enums.keys.sort.join(' '), 'c d', 'the block sees its own enum';
    is GLOBAL::E.enums.keys.sort.join(' '), 'a b', 'GLOBAL:: names the package enum';
    is E(1).raku, 'E::d', 'E(1) is a value of the block\'s enum';
    is-deeply (c ~~ E, a ~~ E), (True, False), 'smartmatch tells the values apart';
    is c.raku, 'E::c', '.raku has the plain name';
    is E.^name, 'E', '^name has the plain name';
    is c.WHICH.Str, 'E|0', '.WHICH has the plain name';
    nok c === a, 'values of the two enums are not identical';
    is takes(b), 'b', 'an outer routine takes a value of the outer enum';
    dies-ok { takes(c) }, 'and refuses one of the block\'s enum';
    is gives(), b, 'an outer routine returns a value of the outer enum';
    is hands(b), b, 'also one it was given';
    dies-ok { hands(c) }, 'and may not return one of the block\'s enum';
    is stores(b), b, 'a variable of an outer routine has the outer type';
    my E $v = c;
    dies-ok { $v = a }, 'a variable of the block refuses a value of the outer enum';
    is (1, 0).map({ E($_) }).join(' '), 'd c', 'a closure of the block sees its enum';
    is EVAL('E.enums.elems ~ E(1)'), '2d', 'so does an EVAL';
    my enum Plain <px>;
    is Plain.enums.elems, 1, 'a second enum beside the first';
}
is E.enums.keys.sort.join(' '), 'a b', 'the outer enum is unchanged after the block';
is E(1).raku, 'E::b', 'and so is its coercion';
is Plain.enums.elems, 3, 'as is the second one';

{
    my subset S of Int where 4;
    is three(), 3, 'a return type is not the calling block\'s subset';
}

if True { my enum E <e>; is E.enums.elems, 1, 'an if body'; }
is E.enums.elems, 2, 'the outer enum after an if body';
for 1, 2 { my enum E <f>; is E.enums.elems, 1, "a loop body, turn $_"; }
is E.enums.elems, 2, 'the outer enum after a loop';

is-deeply in-routine().map(*.Str).List, ('1', 'True', 'ony', 'b'), 'a routine\'s own enum';
is-deeply in-routine().map(*.Str).List, ('1', 'True', 'ony', 'b'), 'on each call';
is E.enums.elems, 2, 'the outer enum after the calls';

{
    my @seen;
    { my enum Side <x y>; @seen.push: x, Side; }
    { my enum Side <z>; @seen.push: z, Side; nok @seen[0] ~~ Side, 'a sibling block\'s enum is another type'; }
    nok @seen[2] ~~ @seen[1], 'in both directions';
    is @seen.map(*.^name).join(' '), 'Side Side Side Side', 'with one name';
}

{
    my enum Signal <SIGFOO>;
    is Signal.enums.elems, 1, 'a core enum\'s name';
    nok SIGINT ~~ Signal, 'a core value is not of the block\'s enum';
    is SIGINT.raku, 'Signal::SIGINT', 'and keeps its own type';
}
ok Signal.enums.elems > 5, 'the core enum after the block';
