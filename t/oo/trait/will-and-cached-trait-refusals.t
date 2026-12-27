use Test;

# `will NAME BLOCK` on an attribute, `also is cached`, and a user trait that a
# class names twice (#23411). The expectations are those of rakudo 2026.12.

plan 11;

sub report(Str $code) {
    try EVAL $code;
    ($!.gist // '')
}

my $will = report 'class A { has $.x will nosuch { } }';
ok $will.contains("Can't use unknown trait 'will' -> 'nosuch' in an attribute declaration."),
    'an unknown will trait of an attribute';
ok $will.contains('has <HERE>$.x will nosuch'), 'its place';
ok $will ~~ /'expecting any of:' \s+ lazy/, 'what it expects';
ok report('if 0 { class A { has $.x will nosuch { } } }').contains('unknown trait'),
    'refused in a class that is never reached';

my @applied;
multi trait_mod:<will>(Attribute $a, &block, :$noted!) { @applied.push: $a.name, block() }
class B { has $.x will noted { 5 }; has $.y will noted { } }
is @applied[^2].join(' '), '$!x 5', 'a handler gets the block';
is @applied[2], '$!y', 'an empty { } is a block too';
EVAL 'class C { has $.z will noted { 6 } }';
is @applied[*-1], 6, 'an EVAL reaches the handler around it';

my $cached = report 'sub f { 1; also is cached }';
ok $cached.contains("please 'use experimental :cached;'"), 'also is cached needs the pragma';
ok $cached.contains('1; <HERE>also is cached'), 'and is pointed at';
ok report('class A { method m { also is cached } }').contains('{ <HERE>also is cached'),
    'in a method';

my $marked;
multi trait_mod:<is>(Mu:U $, :$marked-here!) { $marked++ }
class D is marked-here { also is marked-here }
is $marked, 2, 'a trait of the header may stand in the body again';
