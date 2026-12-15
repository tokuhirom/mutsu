use Test;

# #9929: `Str.comb(Regex)` on a long subject finds its matches as the Seq is
# pulled, so a prefix (`.head`, `.first`, an iterator's `pull-one`) does not
# scan the whole subject. Every expectation was checked against rakudo.

plan 17;

my $s = "a" x 10_000;
is-deeply $s.comb(/a/).head(2), ("a", "a").Seq, '.head(2) takes two matches';
is $s.comb(/a/).elems, 10_000, 'a full read finds every match';
is-deeply $s.comb(/a/, 3), ("a", "a", "a").Seq, 'a limit caps the matches';
is $s.comb(/a/).first, 'a', '.first';
is $s.comb(/a/).^name, 'Seq', 'still a Seq';
nok $s.comb(/a/).is-lazy, 'not a lazy (infinite) Seq';

my $t = ("ab" x 3000) ~ "xyz";
is $t.comb(/b/).elems, 3000, 'matches spread over the subject';
is-deeply $t.comb(/x | y/).List, ("x", "y"), 'matches near the end';
is-deeply $t.comb(/^a/).List, ("a",), 'an anchored pattern matches once';
is-deeply $t.comb(/z$/).List, ("z",), 'an end anchor';
is $t.comb(/''/).elems, 6004, 'an empty match advances one char';
is ([~] $t.comb(/\w ** 2/)).chars, 6002, 'non-overlapping two-char matches';

my $u = "äb" x 3000;
is-deeply $u.comb(/ä/).head(3), ("ä", "ä", "ä").Seq, 'a non-ASCII subject';

my $it = $s.comb(/a/, 2).iterator;
is $it.pull-one ~ $it.pull-one, 'aa', 'pull-one resumes the scan';
ok $it.pull-one =:= IterationEnd, 'and ends at the limit';

my @got;
for $s.comb(/a/, 2) { @got.push($_) }
is-deeply @got, ["a", "a"], 'a for loop';

is ("é" x 5000).comb(/:m e/).elems, 5000, ':ignoremark';
