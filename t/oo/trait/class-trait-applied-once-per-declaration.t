use Test;

# A user trait of a class declared in a routine or a loop body is applied once,
# to the one type the declaration makes (#23411). The counts are read at the
# end: rakudo applies the traits while it compiles.

plan 7;

my %seen;
multi trait_mod:<is>(Mu:U $type, :$rec!) {
    %seen{$rec}++;
    $type.^add_method('mark', method { $rec });
}

my @types;
sub in-routine { my class C is rec('c') { method m { 5 } }; @types.push(C); C.mark }
is in-routine(), 'c', 'the trait applies';
is in-routine(), 'c', '... and what it did stays on the type';
ok @types[0] === @types[1], 'one type per declaration';

for 1..3 -> $i { my class D is rec('d') { method m { $i } } }
my $entries = 0;
sub with-body { my class E is rec('e') { $entries++ } }
with-body() for ^3;
is $entries, 3, 'the statements of a class body run on every entry';

is %seen<c>, 1, 'a class in a routine: applied once';
is %seen<d>, 1, 'a class in a loop body: once';
is %seen<e>, 1, 'a class whose body runs on every entry: once';
