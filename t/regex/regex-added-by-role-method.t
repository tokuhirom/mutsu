use Test;

# A `my regex` that a role's method declares, added to the class as its rule:
# `Grammar::PrettyErrors` gives a grammar its `ws` this way (#24415).
plan 5;

my @found;
my $calls = 0;

role Watched[$ws = 'ws'] {
    method new(|c) {
        return callsame unless self.defined;
        unless self.^find_method($ws).^name ~~ / 'Regex' / {
            my regex whitespace { <!ww> \s* }
            self.^add_method('ws', &whitespace);
            self.^compose;
        }
        @found.push: self.^find_method($ws).^name;
        self.^find_method($ws).wrap: -> $match, |rest { $calls++; callsame };
        callsame;
    }
}

grammar G does Watched { rule TOP { a b } }

my $g = G.new;
is ~$g.parse('a b'), 'a b', 'the grammar parses with the added rule';
is-deeply @found, ['Regex'], 'the class finds the rule';
ok $calls > 0, 'a wrapper of the rule runs';

role Adds {
    method add { my regex digits { \d+ }; self.^add_method('num', &digits) }
}
grammar H does Adds { token TOP { <num> } }
H.add;
is H.^find_method('num').^name, 'Regex', 'the rule is there for a type object too';
is ~H.parse('42')<num>, '42', 'and a subrule call reaches it';
