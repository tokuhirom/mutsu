use Test;

plan 10;

grammar Letters {
    token TOP { <letter>+ }
    token letter { <alpha> }
}
class Actions { method TOP($/) { make $/.Str.uc } }

my $returned;
multi sub trait_mod:<is>(Mu:U $grammar, :$foreign!) {
    my ($name, $parser, $actions) = $foreign.List;
    $grammar.^add_method($name, my method () {
        $returned = $parser.subparse(self.orig, :pos(self.to), :$actions)
    });
}

my $seen;
multi sub trait_mod:<is>(Mu:U $grammar, :$marked!) {
    $seen = $grammar.^name if $marked;
}

grammar Document is foreign('letters', Letters, Actions) is marked {
    token TOP { <digit> <letters> }
}

is $seen, 'Document', 'an argumentless trait receives the grammar';
my $match = Document.parse('7abc');
ok $match, 'the added method participates in the grammar';
is $match<letters>.Str, 'abc', 'the subparse starts at the current offset';
is $match<letters>.made, 'ABC', 'the subparse retains its actions result';
is $match<letters><letter>.head.Str, 'a', 'the returned match retains nested captures';
ok $match<letters> ~~ Letters, 'the captured Match retains the foreign grammar type';
ok $match<letters> === $returned, 'the capture is the returned Match object';
is Document.^can('letters').elems, 1, 'the custom trait installs the method once';

grammar DifferentSubject {
    token TOP { $<other>=<.external> 'y' }
    method external { 'a' ~~ / $<letter>=(.) / }
}
my $other = DifferentSubject.parse('xy')<other>;
is $other.orig, 'a', 'the returned Match retains its own subject through a capture alias';
is $other<letter>.Str, 'a', 'an aliased method result retains nested captures';
