use Test;

# What the coercion's own method throws is the answer, for a parameter, a
# variable, a return value and an attribute (#23531).

plan 24;

sub date(Date() $x) { $x }
throws-like { date('xx') }, X::Temporal::InvalidFormat, 'a Date() parameter';
throws-like { my Date() $x = 'xx' }, X::Temporal::InvalidFormat, 'a Date() variable';
throws-like { (sub (--> Date()) { 'xx' })() }, X::Temporal::InvalidFormat, 'a Date() return value';
throws-like { date(5) }, X::Coerce::Impossible, 'a value with no way to a Date';

sub moment(DateTime() $x) { $x }
is moment(0), '1970-01-01T00:00:00Z', 'DateTime() takes a number';

class New { method new(Str $x) { die 'from new' } }
class Coerce { method COERCE(Str $x) { die 'from COERCE' } }
class Plain { }
sub by-new(New() $x) { }
throws-like { by-new('a') }, X::AdHoc, message => 'from new', 'an exception of new';
throws-like { by-new(5) }, X::Coerce::Impossible, 'a new that does not take the value';
sub by-default(Plain() $x) { }
throws-like { by-default('a') }, X::Coerce::Impossible, 'the default constructor takes no positional';

class A {
    has Date() $.date is rw;
    has New() $.new-one;
    has Coerce() $.coerce;
    has Int() $.int is rw;
    has Plain() $.plain;
}
throws-like { A.new(date => 'xx') }, X::Temporal::InvalidFormat, 'an attribute given a bad string';
throws-like { A.new(new-one => 'x') }, X::AdHoc, message => 'from new', 'an attribute by new';
throws-like { A.new(coerce => 'x') }, X::AdHoc, message => 'from COERCE', 'an attribute by COERCE';
throws-like { A.new(int => 'zz').int.sink }, X::Str::Numeric, 'an Int() attribute';
throws-like { A.new(plain => 5) }, X::Coerce::Impossible, 'an attribute with no way to its type';
is A.new(date => '2020-01-02').date.year, 2020, 'a good string is converted';
is-deeply A.new(int => '7').int, 7, 'so is a number';
class Default { has Date() $.d = 'xx' }
throws-like { Default.new }, X::Temporal::InvalidFormat, 'a bad default';

sub rat(Rat() $x) { $x }
is rat(Inf).raku, '<1/0>', 'Rat() of Inf';
is rat(-Inf).raku, '<-1/0>', 'Rat() of -Inf';
is rat(NaN).raku, '<0/0>', 'Rat() of NaN';
is rat(1e20), 100000000000000000000, 'Rat() of a large Num';
is rat(-2.5e0), -2.5, 'Rat() of a small one';

is 1e20.Rat, 100000000000000000000, '.Rat of a Num past 2**63';
is (-1e30).Rat, -1000000000000000019884624838656, '.Rat of a negative one';
is 1e20.FatRat.raku, 'FatRat.new(100000000000000000000, 1)', '.FatRat of one';
