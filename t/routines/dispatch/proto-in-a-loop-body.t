use Test;

# A `proto` in the body of a loop hides an outer routine of the name, on every
# pass, and dispatches to the candidates of the body.

plan 15;

my @got;
for 5, 7 -> $v {
    proto a(|) {*}
    multi a(Int $x) { $x + $v }
    multi a(Str $x) { "$x$v" }
    @got.push: a(1), a('s');
}
is @got, [6, 's5', 8, 's7'], 'a for with a parameter';

for 1, 2 {
    proto b($x) { {*} + 10 }
    multi b(Int $x) { $x }
    is b(1), 11, "a proto with a body, pass $_";
}

proto f(|) {*}
multi f(Int $x) { 3 }

for 1, 2 {
    proto f(|) {*}
    multi f(Int $x) { 4 }
    is f(1), 4, "for hides an outer proto, pass $_";
}
is f(1), 3, 'the outer proto after the for';

my $i = 0;
while $i++ < 2 {
    proto f(|) {*}
    multi f(Int $x) { 5 }
    is f(1), 5, "while hides an outer proto, pass $i";
}
is f(1), 3, 'the outer proto after the while';

loop (my $j = 0; $j < 2; $j++) {
    proto f(|) {*}
    multi f(Int $x) { 6 }
    is f(1), 6, "loop hides an outer proto, pass $j";
}

sub s($x) { 1 }
for 1 {
    proto s(|) {*}
    multi s(Int $x) { 2 }
    is s(1), 2, 'a proto hides an outer sub';
}
is s(1), 1, 'the outer sub after the loop';

@got = ();
for 1, 2 {
    proto n(|) {*}
    multi n(Int $x) { 3 }
    for 1, 2 {
        proto n(|) {*}
        multi n(Int $x) { 4 }
        @got.push: n(1);
    }
    @got.push: n(1);
}
is @got, [4, 4, 3, 4, 4, 3], 'nested loops';

throws-like 'for 1 { proto z(|) {*}; proto z(|) {*} }', X::Redeclaration,
    'two protos of a name in one body';
