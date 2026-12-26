use Test;

# `.say`, `.put` and `.note` of an object whose class has a `print` of its own
# call that `print` and end the line on `$*OUT`. `Match` is such a class.

plan 32;

class Sink {
    has $.text = "";
    method print(*@parts) { $!text ~= @parts.join; True }
    method print-nl { $!text ~= "\n"; True }
    method nl-out { "\n" }
}

sub written(&code) {
    my $*OUT = Sink.new;
    code();
    $*OUT.text
}

"abc" ~~ /b(.)/;
my $m = $/;
is written({ $m.say }), "bc\n", '.say of a Match writes its text';
is written({ $m.put }), "bc\n", '.put of a Match writes its text';
is written({ $m.note }), "bc\n", '.note of a Match writes its text to $*OUT';
is written({ $m[0].say }), "c\n", 'a capture';
is written({ .say for "a1b2" ~~ m:g/\d/ }), "1\n2\n", 'each match of a :g';
is written({ $m.list>>.say }), "c\n", 'under a hyper';
is written({ say $m }), $m.gist ~ "\n", 'the say routine keeps the gist';
is written({ ($m,).say }), "({$m.gist})\n", 'so does a list of matches';
is $m.gist, "｢bc｣\n 0 => ｢c｣", 'the gist itself is unchanged';
is written({ Match.new(:orig("abc"), :from(1), :pos(2)).say }), "b\n", 'a Match made by hand';

grammar G { token TOP { a } }
is written({ G.parse("a").say }), "a\n", 'the match of a grammar';
throws-like { G.say }, Exception, message => /'Cannot look up attributes in a G type object'/,
    'a grammar has no text to say';

class Plain { method print() { $*OUT.print("P"); 5 }; method gist { "g" } }
is written({ Plain.new.say }), "P\n", 'a user print answers .say';
is written({ Plain.new.put }), "P\n", 'and .put';
is written({ Plain.new.note }), "P\n", 'and .note';
is written({ Plain.say }), "P\n", 'of the type object too';
is written({ say Plain.new }), "g\n", 'but not the say routine';
is written({ (Plain.new, Plain.new)>>.say }), "P\nP\n", 'under a hyper';
{
    my $*OUT = Sink.new;
    my $answer = Plain.new.say;
    my $kept = $*OUT.text;
    is-deeply $answer, True, '.say answers True';
    is $kept, "P\n", 'after writing';
}

class Ends { method print() { $*OUT.print("E") }; method nl-out { "|" } }
is written({ Ends.new.say }), "E|", "the object's own nl-out ends the line";

class Above { method print() { $*OUT.print("A") }; method say() { callsame } }
is written({ Above.new.say }), "A\n", 'callsame out of a user say';

role R { method print() { $*OUT.print("R") } }
class Composed does R { }
is written({ Composed.new.say }), "R\n", 'a print composed from a role';
is written({ (5 but R).say }), "R\n", 'a print mixed in';
is written({ (class :: is Composed { }).new.say }), "R\n", 'an inherited print';

class Multi { multi method print() { $*OUT.print("M") }; method gist { "g" } }
is written({ Multi.new.say }), "g\n", "a multi without a proto only joins Mu's print";
class Proto { proto method print(|) {*}; multi method print() { $*OUT.print("M") } }
is written({ Proto.new.say }), "M\n", 'a proto of its own replaces it';

class List-like is Array { method print() { $*OUT.print("L") } }
is written({ List-like.new.say }), "L\n", 'a subclass of Array';

class Hash-like is Hash { method print() { $*OUT.print("H") } }
is written({ Hash-like.new.say }), "H\n", 'a subclass of Hash';

class Own { submethod print() { $*OUT.print("S") } }
class Heir is Own { method gist { "heir" } }
is written({ Own.new.say; Heir.new.say }), "S\nheir\n", 'a submethod answers for its own class only';

class Refuses { method print() { fail "no" } }
throws-like { Refuses.new.say }, Exception, message => 'no', 'a Failure of print is thrown';
class Needs { method print($x) { } }
throws-like { Needs.new.say }, Exception, message => /'Too few positionals'/, 'a print that needs an argument';
