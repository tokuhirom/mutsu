use Test;

# What a `where` clause can name while the binder asks it: the topic, the
# parameter itself, its placeholders, earlier parameters, outer variables.

my $x = 'outer';
my $limit = 2;
my $seen;

sub helper($v) { $v.chars > $limit }

sub by-topic($x where .chars > 2)            { "$x" }
sub by-name($x where { $x.chars > 2 })       { "$x" }
sub by-name-expr($x where $x.chars > 2)      { "$x" }
sub by-placeholder($x where { $^n.chars > 2 }) { "$x" }
sub by-two($x where { $^n.chars > 2 && $n ne 'four' }) { "$x" }
sub by-helper($x where { helper($x) })       { "$x" }
sub by-closure($x where { (1..1).map({ $x.chars > 2 }).all }) { "$x" }
sub by-earlier($a, $x where { $x ne $a })    { "$x" }
sub by-eval($x where { use MONKEY-SEE-NO-EVAL; EVAL('$x.chars > 2') }) { "$x" }
sub by-default($x where { $x.chars > 2 } = 'abc') { "$x" }
sub optional($x? where { !$x.defined || $x.chars > 2 }) { $x // 'none' }
sub named-topic(:$x where { !.defined || .chars > 2 }) { $x // 'none' }
sub named-own(:$x where { !$x.defined || $x.chars > 2 }) { $x // 'none' }
sub an-array(@x where { @x.elems > 2 })         { "@x[]" }
sub an-array-topic(@x where .elems > 2)         { "@x[]" }
sub a-hash(%x where { %x<a>:exists })          { %x<a> }
sub code(&x where { x() > 2 })               { x() }
sub term(\x where { x > 2 })                 { x }
sub slurpy(*@x where { @x.elems > 2 })       { "@x[]" }
sub capture(|x where { x.elems > 2 })        { x.elems }
sub dynamic($*x where { reads-dynamic() > 2 }) { $*x }
sub reads-dynamic() { $*x }
sub sub-signature([$a, $b] where { .elems == 2 }) { "$a $b" }
sub outer-write($x where { $seen = $_; True }) { $seen }

my &pointy = -> $x where { $x.chars > 2 } { "$x" };

class C {
    has $.min = 2;
    method by-topic($x where .chars > 2)      { "$x" }
    method by-name($x where { $x.chars > 2 }) { "$x" }
    method by-self($x where { $x.chars > self.min }) { "$x" }
    method by-placeholder($x where { $^n.chars > 2 }) { "$x" }
    method attribute($!min where { $!min > 2 }) { $!min }
}

for 1..3 -> $round {
    for &by-topic, &by-name, &by-name-expr, &by-placeholder, &by-two, &by-helper, &by-closure, &by-eval, &by-default, &optional, &pointy {
        my $name = .name || 'pointy';
        is $_('abc'), 'abc', "$name takes the value, round $round";
        dies-ok { $_('ab') }, "$name refuses one, round $round";
    }
    is by-default(), 'abc', 'the default is asked';
    is optional(), 'none', 'the omitted value is asked';
    is by-earlier('ab', 'abc'), 'abc', 'an earlier parameter';
    dies-ok { by-earlier('abc', 'abc') }, 'an earlier parameter refuses';
    is named-topic(x => 'abc'), 'abc', 'named, by topic';
    is named-topic(), 'none', 'named and omitted, by topic';
    dies-ok { named-topic(x => 'ab') }, 'named, by topic, refused';
    is named-own(x => 'abc'), 'abc', 'named, by name';
    dies-ok { named-own(x => 'ab') }, 'named, by name, refused';
    is an-array([1, 2, 3]), '1 2 3', 'an array';
    dies-ok { an-array([1, 2]) }, 'an array refused';
    is an-array-topic([1, 2, 3]), '1 2 3', 'an array, by topic';
    dies-ok { an-array-topic([1, 2]) }, 'an array, by topic, refused';
    is a-hash({ a => 5 }), 5, 'a hash';
    dies-ok { a-hash({ b => 5 }) }, 'a hash refused';
    is code({ 3 }), 3, 'a code parameter';
    dies-ok { code({ 1 }) }, 'a code parameter refused';
    is term(3), 3, 'a sigilless parameter';
    dies-ok { term(1) }, 'a sigilless parameter refused';
    is slurpy(1, 2, 3), '1 2 3', 'a slurpy';
    dies-ok { slurpy(1, 2) }, 'a slurpy refused';
    is capture(1, 2, 3), 3, 'a capture';
    dies-ok { capture(1, 2) }, 'a capture refused';
    is dynamic(3), 3, 'a dynamic parameter, read by a routine the clause calls';
    dies-ok { dynamic(1) }, 'a dynamic parameter refused';
    is sub-signature([1, 2]), '1 2', 'a sub-signature';
    is outer-write($round), $round, 'a write to an outer variable';

    my $c = C.new;
    for <by-topic by-name by-self by-placeholder> -> $m {
        is $c."$m"('abc'), 'abc', "method $m, round $round";
        dies-ok { $c."$m"('ab') }, "method $m refuses, round $round";
    }
    is C.new.attribute(3), 3, 'an attribute parameter';
    dies-ok { C.new.attribute(1) }, 'an attribute parameter refused';

    is $x, 'outer', 'the outer variable of the same name is untouched';
    given 'topic' {
        by-topic('abc');
        by-placeholder('abc');
        try by-name('a');
        is $_, 'topic', 'the topic is given back';
    }
}

done-testing;
