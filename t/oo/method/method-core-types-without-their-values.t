use v6;
use Test;

# Core methods called on a type object, with arguments their signature does not
# take, or on the numbers and texts of a mixed kind (#25031).

plan 35;

for List, Array -> $type {
    my $name = $type.^name;
    throws-like { $type.join },         X::Parameter::InvalidConcreteness, "$name.join";
    throws-like { $type.join(",") },    X::Parameter::InvalidConcreteness, "$name join with a separator";
    throws-like { $type.eager },        X::Parameter::InvalidConcreteness, "$name.eager";
    throws-like { $type.permutations }, Exception,
        message => /'Cannot look up attributes in a ' $name ' type object'/, "$name.permutations";
    throws-like { $type.combinations(2) }, Exception,
        message => /'Cannot look up attributes in a ' $name ' type object'/, "$name combinations of two";
}
is-deeply List.flat, (List,), 'List.flat is a List';
is-deeply Hash.flat, (Hash,), 'Hash.flat is a List';

{
    my @warnings;
    my $parts;
    {
        $parts = Int.split("a").List;
        CONTROL { when CX::Warn { @warnings.push(.message); .resume } }
    }
    is-deeply $parts, ("",), 'a Cool type object splits as an empty string';
    is @warnings.elems, 1, '... with a warning';
}
throws-like { Str.split("a") }, X::Multi::NoMatch, 'Str.split wants a defined string';
throws-like { Str.sprintf }, Exception, message => /'Cannot unbox a type object (Str)'/, 'Str.sprintf';

throws-like { Seq.new(2) },    X::Multi::NoMatch, 'Seq.new wants an Iterator';
throws-like { Seq.new(1, 2) }, X::Multi::NoMatch, 'Seq.new takes one';
is-deeply Seq.new((1, 2).iterator).List, (1, 2), 'Seq.new of an iterator';
is-deeply \(1).new, \(), 'new on a Capture starts empty';
is-deeply \(1).new(:list(3, 4)), \(3, 4), '... and reads :list';
throws-like { \(1).new(2) },  X::Constructor::Positional, 'Capture.new with a positional';
throws-like { Match.new(2) }, X::Constructor::Positional, 'Match.new with a positional';

for Date, DateTime -> $type {
    my $name = $type.^name;
    my $made = $type.new;
    nok $made.defined, "$name.new is a Failure";
    is $made.exception.message, "Cannot call $name.new with no parameters", '... that names the type';
}

is <42>.DateTime, DateTime.new(42), 'an allomorph is a number of seconds';
throws-like { "a".IO.extension(2) }, X::Multi::NoMatch, 'extension wants a Str';
throws-like { bag(1).fmt(2) },       X::Multi::NoMatch, 'QuantHash.fmt wants a Str';
throws-like { Blob.new(1).match("a") }, X::Buf::AsStr, 'a Blob has no text to match';
throws-like { "a".IO.unival },       X::Str::Numeric, 'the unival of a path reads a number';
throws-like { (class { }).new.flat(2) }, X::Multi::NoMatch, 'Any.flat takes no level';
throws-like { now.value }, X::Method::NotFound, 'an Instant has no value';
is Bag.new($[1, 2]).raku, '([1, 2]=>1).Bag', 'the keys of Bag.raku are not itemized';
