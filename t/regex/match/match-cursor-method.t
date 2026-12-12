use Test;

# `.CURSOR` is the receiver itself (rakudo: `method CURSOR() { self }`):
# JSON::Pointer reads `self.CURSOR.pos` / `.orig` in a grammar method.

plan 6;

my @got;
grammar G {
    token TOP { "a" <.probe> "b" }
    method probe {
        @got.push: self.CURSOR.pos, self.CURSOR.orig, self.CURSOR === self;
        self
    }
}
ok G.parse("ab"), 'the grammar parses';
is @got[0], 1, '.CURSOR.pos in a grammar method';
is @got[1], 'ab', '.CURSOR.orig';
ok @got[2], '.CURSOR is the invocant';

"x" ~~ /x/;
ok $/.CURSOR === $/, '.CURSOR of a Match is the Match';
ok Match.CURSOR === Match, '.CURSOR of the type object';
