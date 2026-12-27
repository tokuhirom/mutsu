use v6;
use Test;

# A declared regex called by its name gets a cursor, as a rule call does
# (#24838). It used to answer a Regex.

my regex plain { b }
my regex takes($a) { $a }
my regex slurps(*@a) { x }

sub message(&code) {
    my $result = try code();
    $! ?? $!.message.subst(/\s+/, ' ', :g) !! "lived: $result.raku()";
}

my $int = /"No such method '!cursor_start' for invocant of type 'Int'"/;

subtest 'an argument that is no cursor' => {
    like message({ plain(5) }), $int, 'plain(5)';
    like message({ &plain(5) }), $int, '&plain(5)';
    like message({ 5.&plain }), $int, '5.&plain';
    like message({ (1, 2).map(&plain).eager }), $int, 'map(&plain)';
    like message({ slurps(1, 2, 3) }), $int, 'a slurpy regex takes any number';
    like message({ plain("a") }), /"'!cursor_start' for string 'a'"/, 'a string';
}

subtest 'the cursor counts as an argument' => {
    like message({ plain() }), /'expected 1 argument but got 0'/, 'none';
    like message({ plain(1, 2) }), /'expected 1 argument but got 2'/, 'two';
    like message({ takes(1) }), /'expected 2 arguments but got 1'/, 'a parameter';
}

subtest 'a cursor' => {
    "abc" ~~ /a/;
    my $next = plain($/);
    isa-ok $next, Match, 'answers a Match';
    is $next.to, 2, 'matched where the cursor stood';
    is-deeply <abc xyz>.grep(&plain).List, ("abc",), 'a matcher is not called';
}

grammar G {
    token t { x }
    token u($a) { $a }
    method m { self.t }
}
class C { token t { x } }

subtest 'a rule called as a method' => {
    is G.subparse("xy", :rule<m>), 'x', 'on the cursor of a parse';
    like message({ G.t }), /'Cannot look up attributes in a G type object'/, 'a grammar type object';
    like message({ G.?t }), /'Cannot look up attributes in a G type object'/, 'it has the method';
    like message({ G.t(5) }), /'expected 1 argument but got 2'/, 'one argument too many';
    like message({ G.new.t(5) }), /'expected 1 argument but got 2'/, 'on an instance';
    like message({ G.new.u }), /'expected 2 arguments but got 1'/, 'one too few';
    like message({ C.new.t }), /"'!cursor_start' for invocant of type 'C'"/, 'an object that is no Match';
    like message({ C.t }), /"'!cursor_start' for invocant of type 'C'"/, 'and its type object';
}

done-testing;
