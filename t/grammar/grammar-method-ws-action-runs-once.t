use Test;

# A backtracking rule called where a grammar method could re-enter it (here a
# user `method ws`) has its ends computed eagerly. Its action runs once, for
# the end the match keeps, not once per computed end (#21970).

plan 6;

my $calls = 0;
grammar GW {
    regex TOP { :s <ol> { $*SEEN = $<ol>.made } }
    regex ol { :s <o>+ %% ',' }
    regex o { ':' \w+ }
    token customws { \s* }
    method ws() { self.customws }
}
class A {
    method o($/)  { make ~$/ }
    method ol($/) { $calls++; make $<o>.map({ .made }).join('|') }
}

my $*SEEN;
my $s = (1..30).map({ ":c$_" }).join(', ');
my $m = GW.parse($s, :actions(A));
ok $m, 'parses';
is $calls, 1, 'the ol action ran once';
is $m<ol>.made, (1..30).map({ ":c$_" }).join('|'), 'its made value covers every item';
is $*SEEN, $m<ol>.made, 'a code block after the call sees the made value';

$calls = 0;
my $big = (1..300).map({ ":c$_" }).join(', ');
my $t = now;
ok GW.parse($big, :actions(A)), 'a 300-item list parses';
is $calls, 1, 'and the action still runs once';
diag "300 items: {(now - $t).round(.01)}s";
