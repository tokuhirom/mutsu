use Test;

# A user trait of a class declared in a routine or a loop body is applied once,
# to the one type the declaration makes (#23411).

plan 7;

my @seen;
multi trait_mod:<is>(Mu:U $type, :$rec!) { @seen.push($rec); $type.^add_method('mark', method { $rec }) }

my @types;
sub in-routine { my class C is rec(1) { method m { 5 } }; @types.push(C); C.mark }
is in-routine(), 1, 'the trait applies';
is in-routine(), 1, '... and what it did stays on the type';
is-deeply @seen, [1], '... which it was applied to once';
ok @types[0] === @types[1], 'one type per declaration';

@seen = ();
for 1..3 -> $i { my class D is rec('d') { method m { $i } } }
is-deeply @seen, ['d'], 'a class in a loop body';

@seen = ();
my $entries = 0;
sub with-body { my class E is rec(2) { $entries++ } }
with-body() for ^3;
is-deeply @seen, [2], 'a class whose body runs on every entry';
is $entries, 3, '... still runs it';
