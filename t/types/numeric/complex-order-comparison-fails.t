use Test;

# Comparing a Complex that is no real number answers a Failure (#24992).

plan 8;

my $r = 2i < 2;
isa-ok $r, Failure, '< answers a Failure';
nok $r.defined, 'that is not defined';
for { 2i > 2 }, { 2i <= 2+0i }, { 1 < 2i }, { 2i >= 2 } -> &compare {
    my $f = compare();
    isa-ok $f, Failure;
    $f.so;
}
{ my $f = (2i <=> 2); isa-ok $f, Failure, '<=> answers a Failure'; $f.so }
ok 2+0i < 3, 'a Complex without an imaginary part compares';
