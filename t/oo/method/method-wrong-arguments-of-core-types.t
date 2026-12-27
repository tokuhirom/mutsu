use v6;
use Test;

# #25031: every public core method called on every core value, compared with
# rakudo.

plan 56;

sub message-of(&code) {
    my $answer = try code();
    return $!.message if $!;
    $answer ~~ Failure ?? $answer.exception.message !! 'lived: ' ~ $answer.raku;
}

sub too-many(&code, $what) {
    like message-of(&code), /^ 'Too many positionals passed; expected 1 argument but got 2' /, $what;
}

# The number of arguments is checked before the invocant and its kind.
too-many { 5.abs(2) }, 'Int.abs on an instance';
too-many { Int.abs(2) }, 'Int.abs on the type object';
too-many { Int.sin(2) }, 'Int.sin on the type object';
too-many { Order.sin(2) }, 'a numeric method on an enum';
too-many { "a/b".IO.sin(2) }, 'a numeric method on a path that is no number';
too-many { now.sin(2) }, 'Instant.sin';
too-many { Bool.enums(2) }, 'Bool.enums';

# A Duration and an Instant have numeric methods.
is-approx Duration.new(0).cos, 1, 'Duration.cos';
is-approx Duration.new(1).sinh, 1.sinh, 'Duration.sinh';

# A type that has no candidate for the argument.
like message-of({ 5.are(2) }), /^ 'Cannot resolve caller are(Int:D: Int:D)' /, '.are of a value';
like message-of({ (1, 2).are(5) }), /^ 'Cannot resolve caller are(List:D: Int:D)' /, 'List.are of a value';
ok 5.are(Int), '.are of a type still answers';
like message-of({ Any.reduce(2) }), /^ 'Cannot resolve caller reduce(Any:U: Int:D)' /, 'Any.reduce(2)';
like message-of({ Any.deepmap(2) }), /^ 'Cannot resolve caller deepmap(Any:U: Int:D)' /, 'Any.deepmap(2)';
like message-of({ Any.flatmap(2) }), /^ 'Cannot resolve caller flatmap(Any:U: Int:D)' /, 'Any.flatmap(2)';
like message-of({ Int.classify(2) }), /'categorize-list' | 'classify-list(Hash[Mu,Mu,Any]:D: Int:D, Int:U'/, 'Int.classify(2)';
like message-of({ 5.categorize(2) }), /'categorize-list(Hash[Mu,Mu,Any]:D: Int:D, List:D'/, '5.categorize(2)';

# A type object is named in the message.
like message-of({ Any.map(2) }), /^ 'Cannot map a Any using' /, 'Any.map(2)';
like message-of({ Any.grep() }), /^ 'Cannot resolve caller grep(Any:U: )' /, 'Any.grep()';
like message-of({ Any.sort(2) }), /^ 'Cannot resolve caller sort(List:D: Int:D)' /, 'Any.sort(2)';

# Type objects a method refuses.
like message-of({ Order.pred }), /"must be an object instance of type 'Order'"/, 'Order.pred';
like message-of({ Order.encode }), /^ 'Cannot resolve caller encode(Order:U: )' /, 'Order.encode';
like message-of({ Hash.encode }), /^ 'Cannot resolve caller encode(Hash:U: )' /, 'Hash.encode';
like message-of({ Str.encode }), /^ 'Cannot unbox a type object (Str) to a str' /, 'Str.encode';
like message-of({ Str.uniparse }), /^ 'Cannot resolve caller uniparse(Str:U: )' /, 'Str.uniparse';
like message-of({ Str.parse-names }).words.join(' '), /"must be an object instance of type 'Cool'"/, 'Str.parse-names';
like message-of({ Str.Version }).words.join(' '), /"must be an object instance of type 'Str'"/, 'Str.Version';
like message-of({ Array.rotate }).words.join(' '), /"must be an object instance of type 'List'"/, 'Array.rotate';
like message-of({ Signature.new(2) }), /^ "Default constructor for 'Signature' only takes named arguments" /, 'Signature.new(2)';

# What becomes no number fails or dies, as its `.Numeric` does.
isa-ok "a/b".IO.UInt, Failure, 'path.UInt is a Failure';
isa-ok "a/b".IO.Complex, Failure, 'path.Complex is a Failure';
dies-ok { "a/b".IO.chr }, 'path.chr dies';
is "65".IO.chr, "A", 'path.chr of a number';
isa-ok Inf.Order, Failure, 'Inf.Order is a Failure';
like message-of({ (2**70).Order }), /'71 bit wide bigint'/, 'Order of a big integer';

# `.chrs` of every list, and of a single value.
is slip(65, 66).chrs, "AB", 'Slip.chrs';
is (65..70).chrs, "ABCDEF", 'Range.chrs';
is 65.chrs, "A", 'Int.chrs';
my int @native = 65, 66;
is @native.chrs, "AB", 'chrs of a native array';

# Native arrays keep their type where rakudo's methods do.
my int @a = 3, 1, 2;
is @a.sort.^name, 'array[int]', 'sort of a native array';
is-deeply @a.sort(-*).List, (3, 2, 1), 'sort with a comparator';

# `.new` on an instance keeps the type arguments.
my Int @typed = 4, 5;
is @typed.new(2).^name, 'Array[Int]', '.new on a typed array';
my Int %typed = a => 1;
is %typed.new.^name, 'Hash[Int]', '.new on a typed hash';

# Elements of a junction are the elements.
is [[1, 2], [3]].any.raku, 'any([1, 2], [3])', 'junction of arrays';
ok so [[1, 2], [3]].any == 2, 'its elements compare as arrays';

is (2**70).uniname, '<unassigned>', 'uniname of a big integer';
is Date.new(2024, 2, 29).days-in-year(2), 365, 'days-in-year';
is Date.days-in-year(2024), 366, 'days-in-year of the type';
is-deeply slip(1, 2).roots(2).elems, 2, 'Slip.roots';
is slip(1, 2).Rat, 2.0, 'Slip.Rat';
is X::AdHoc.from-slurpy("a", "b").message, "ab", 'from-slurpy';
is Instant.from-posix(3).from-posix(2), Instant.from-posix(2), 'from-posix on an instance';
is 42.Version, v42, 'Int.Version';
is (1, 2).Version, v1.2, 'List.Version';
nok (now.can('value')), 'an Instant has no value';
is Array[Int].new(1).new(3).^name, 'Array[Int]', '.new on an instance of a typed array';
