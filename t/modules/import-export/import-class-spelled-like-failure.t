use v6;
use Test;
use lib 't/lib';
use OwnFailureClass;
use PrivateCoreNamedSub;

# An imported class spelled like a core type is what the name means in the
# importing scope, in every place that checks a type (#24712).

plan 13;

my $made = Failure.new(file => 1);

my Failure $scalar = $made;
is $scalar.file, 1, 'a typed scalar';

my Failure @array;
@array.push($made);
@array[2] = $made;
is @array[2].file, 1, 'a typed array: push and an element store';

my Failure @listed = $made, $made;
is @listed.elems, 2, 'a typed array: list assignment';

my Failure %hash;
%hash<x> = $made;
is %hash<x>.file, 1, 'a typed hash';

sub takes(Failure $x --> Failure) { $x }
is takes($made).file, 1, 'a parameter and a return type';

my $holder = FailureHolder.new(one => $made);
$holder.many.push($made);
is $holder.one.file, 1, 'an attribute of the module';
is $holder.many.elems, 1, 'an array attribute of the module';
is $holder.make(7).file, 7, 'a typed variable inside the module';

FailureHolder.shared.push($made);
is FailureHolder.shared.elems, 1, 'a class-level array attribute declared with `of`';
FailureHolder.typed.push($made);
is FailureHolder.typed.elems, 1, 'a class-level typed array attribute';

throws-like { @array.push(3) }, X::TypeCheck, 'another value is still refused';
throws-like { my Failure $wrong = 3 }, X::TypeCheck::Assignment,
    'by a scalar as well';

is calls-produce(1, b => 2), 'own 1 2',
    'a private sub of a module hides the builtin of its name (#24725)';
