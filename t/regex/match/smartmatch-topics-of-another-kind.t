use Test;

# What each matcher makes of a topic of another kind.

plan 79;

sub matches(Mu $topic, Mu $matcher, $what) { ok $topic ~~ $matcher, $what }
sub differs(Mu $topic, Mu $matcher, $what) { nok $topic ~~ $matcher, "not $what" }

class C { method Str { "k" } }
class Plain { }

# An object against a range is placed by `cmp`.
differs Plain.new, 0..1, 'an object ~~ 0..1';
differs Plain,     0..1, 'a type object ~~ 0..1';
matches C.new, 'a'..'z', 'an object by its Str';
differs C.new,  'a'..'c', 'an object by its Str, outside';
matches v1.2, 0..3, 'a Version ~~ 0..3';
matches v1.2, v1..v2, 'a Version ~~ v1..v2';
matches \(1, 2), 1..3, 'a Capture by its elements';
differs 'a'.IO, 1..Inf, 'a path ~~ 1..Inf';
matches 'b'.IO, 'a'..'c', 'a path by its text';
is-deeply (Plain.new, 1, 5, 'x').grep(0..2).List, (1,), 'grep with a range';
is (given Plain.new { when 0..1 { 'in' }; default { 'out' } }), 'out', 'when with a range';
nok (0..1).ACCEPTS(Plain.new), 'Range.ACCEPTS';
subset Small where 0..9;
nok Plain.new ~~ Small, 'a subset over a range';

# A number compares with the number of the topic.
for 2, 2.0, 2e0, FatRat.new(2, 1), 2+0i, Duration.new(2) -> $two {
    my $name = $two.^name;
    matches (1, 2),      $two, "a List ~~ $name";
    matches slip(1, 2),  $two, "a Slip ~~ $name";
    matches \(1, 2),     $two, "a Capture ~~ $name";
    matches bag(1, 1),   $two, "a Bag ~~ $name";
    matches 1..2,        $two, "a Range ~~ $name";
    matches 'ab'.NFC,    $two, "a Uni ~~ $name";
    matches '2',         $two, "a string ~~ $name";
}
matches (a => 0.5).Mix, 5e-1, 'a Mix by its total';
matches True, FatRat.new(1, 1), 'True ~~ a FatRat';
matches True, <1>, 'True ~~ an allomorph';
differs 'x', Duration.new(2), 'a word ~~ a Duration';
differs Any, Duration.new(0), 'Any ~~ a Duration';
matches Duration.new(1.5), '1.5', 'a Duration by its Str';
is (given slip(1, 2) { when 2 { 'two' }; default { 'no' } }), 'two', 'when with a number';

# A Capture and a Uni accept only what is identical to them.
differs (1, 2), \(1, 2), 'a List ~~ a Capture';
differs 1, \(1), 'an Int ~~ a Capture';
differs Nil, \(), 'Nil ~~ an empty Capture';
matches \(1, 2), \(1, 2), 'a Capture ~~ a Capture';
differs 'a', 'a'.NFC, 'a string ~~ a Uni';

# A hash and a set look up the elements of a list.
matches ('a', 'b').Seq, %(b => 1), 'a Seq ~~ a hash';
matches ('a', 'b').map(*.lc), %(b => 1), 'an unread Seq ~~ a hash';
matches slip('a', 'b'), %(b => 1), 'a Slip ~~ a hash';
matches 'a'..'c', %(b => 1), 'a Range ~~ a hash';
differs set('a'), %(a => 1), 'a Set ~~ a hash';
matches Buf.new(97), %(97 => 1), 'a Buf ~~ a hash';
matches Buf.new(1, 2), set(1, 2), 'a Buf ~~ a set';
matches Buf.new(1, 2), bag(1, 2), 'a Buf ~~ a bag';

# A Pair asks a method of the topic; `Nil` has them all.
differs Nil, (a => 1), 'Nil ~~ a => 1';
matches Nil, (a => False), 'Nil ~~ a => False';
matches NaN, (isNaN => True), 'NaN ~~ :isNaN';
throws-like { NaN ~~ (nope => 1) }, X::Method::NotFound, 'NaN has no such method';
