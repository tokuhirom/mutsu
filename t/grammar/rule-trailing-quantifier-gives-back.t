use Test;

# In a `rule`, whitespace after a term leaves the term free to give its match
# back when the implicit <.ws> fails. That holds for the last term too, where
# only the closing brace follows the whitespace.

plan 17;

sub to($m) { $m ?? $m.to !! Nil }

my rule optional { a? }
is to("ab" ~~ / ^ <optional> /), 0, 'a? at the end of a rule gives its match back';
is to("a b" ~~ / ^ <optional> /), 2, '... and keeps it when <.ws> matches';
is to("ab" ~~ / ^ <optional> ab /), 2, 'the caller goes on from there';

my rule many { a* }
is to("aab" ~~ / ^ <many> /), 0, 'a* at the end of a rule';
my rule general { a** 0..1 }
is to("ab" ~~ / ^ <general> /), 0, 'a** 0..1 at the end of a rule';
my rule grouped { [a?] }
is to("ab" ~~ / ^ <grouped> /), 0, 'a group of one term at the end of a rule';
my rule separated { a+ % ' ' }
is to("a ab" ~~ / ^ <separated> /), 2, 'a separated list gives its last item back';
my rule after-term { x a? }
is to("x ab" ~~ / ^ <after-term> /), 2, 'after another term';
my rule two { a? a? }
is to("aab" ~~ / ^ <two> /), 0, 'two optional terms';
my rule subrule { <optional> }
is to("ab" ~~ / ^ <subrule> /), 0, 'a subrule call';

my rule plus { a+ }
nok "ab" ~~ / ^ <plus> /, 'a+ has nothing to give back';
my rule captured { (a?) }
nok "ab" ~~ / ^ <captured> /, 'a capture group is committed';
my rule unspaced { a?<.ws>}
nok "ab" ~~ / ^ <unspaced> /, 'a written <.ws> without whitespace: the term is committed';
my token in-token { a? <.ws> }
nok "ab" ~~ / ^ <in-token> /, 'so is it in a token';

my grammar G { rule TOP { <word>? }; token word { \w } }
my $m = G.subparse("ab ab");
ok $m, 'a subparse whose TOP gives everything back succeeds';
is $m.to, 0, '... with an empty match';
nok G.parse("ab"), 'a parse must still reach the end';
