use Test;

# The definedness and truth of `Nil` and of undefined values, asked with a
# method. The sites are run several times: a call site remembers its answer.

plan 27;

my @none;
my $undef;
my $nil := Nil;
my class Plain { }
my class Own { method Bool { False }; method defined { True } }
my class Sub1 is Own { }
my class Hollow { method defined { False } }

for 1, 2 -> $round {
    is-deeply @none.first(5).defined, False, "round $round: .defined of a .first without a match";
    is-deeply @none.first(5).Bool, False, "round $round: its .Bool";
    is-deeply @none.first(5).so, False, "round $round: its .so";
    is-deeply @none.first(5).not, True, "round $round: its .not";
    is-deeply $nil.defined, False, "round $round: a variable bound to Nil";
    is-deeply $undef.Bool, False, "round $round: .Bool of Any";
    is-deeply Plain.Bool, False, "round $round: .Bool of a type object";
    is-deeply Plain.new.Bool, True, "round $round: .Bool of an object";
    is-deeply Sub1.new.Bool, False, "round $round: an inherited Bool";
    is-deeply Hollow.new.Bool, False, "round $round: .Bool asks the object's own .defined";
}

# One site, receivers of several kinds.
my @answers = (Nil, Plain, Plain.new, Own.new, 0, 3, '').map({ .Bool });
is-deeply @answers, [False, False, True, False, False, True, False], '.Bool at one site';
my @defined;
@defined.push(.defined) for Nil, Plain.new, Hollow.new, 3, Int;
is-deeply @defined, [False, True, False, True, False], '.defined at one site';

# The other methods of Nil are its own.
is-deeply @none.first(5).foo, Nil, 'a method Nil does not have';
is-deeply @none.first(5).elems, 1, '.elems';
is @none.first(5).^name, 'Nil', '.^name';

{
    my $failure = Failure.new('oops');
    is-deeply $failure.Bool, False, '.Bool of a Failure';
    is-deeply $failure.handled, True, 'has handled it';
}
