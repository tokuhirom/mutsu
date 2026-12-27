use Test;

# The text of an enum member whose value is an allomorph is that of the value
# (#24992).

plan 7;

{
    my enum N (a => <1>, b => <2>);
    is "x{N::a}", 'x1', 'interpolated';
    ok N::a eq "1", 'compared as text';
    is N::a.Str, 'a', 'its Str method is the name';
    is ~N::a, 'a', 'and so is prefix ~';
    is N::a + 1, 2, 'it is a number as well';
    my enum E (N::a, N::b);
    is E.enums.keys.sort.join(','), '1,2', 'the members of an enum made of such members';
    is E::{'1'}.value, 0, 'are found under that text';
}
