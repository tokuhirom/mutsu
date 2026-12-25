use v6;
use Test;

# The `;` that ends a `:my` declaration in a regex is the one outside every
# block, bracket, quote and comment of its initializer (#23928).

plan 11;

my $r;
'a' ~~ / :my $x := { 1; 2 }; a { $r = $x() } /;
is $r, 2, 'a block with two statements';
'a' ~~ / :my $x2 = do { 1; 2 }; a { $r = $x2 } /;
is $r, 2, 'a `do` block';
'a' ~~ / :my $x3 := (1; 2); a { $r = $x3.elems } /;
is $r, 2, 'a semicolon list';
'a' ~~ / :my $x4 = "a;b"; :my $y = q[;]; a { $r = "$x4$y" } /;
is $r, 'a;b;', 'quotes';
'a;b' ~~ / :my @w = <a;b c>; a ';' b { $r = @w.elems } /;
is $r, 2, 'a word list';
'ab' ~~ / :my %h = (a => { b => 1; }); a b { $r = %h.keys } /;
is $r, 'a', 'a hash in a list';
'a5' ~~ / :my $n = 1 < 2; a :my $m = ($n > 0); 5 { $r = $m } /;
is $r, True, 'less-than and greater-than';
'ab' ~~ / a :my $q = rx/ ';' /; b { $r = $q.^name } /;
is $r, 'Regex', 'a regex';
'ab' ~~ / [ a || :my $x5 = do { 1; 3 }; b { $r = $x5 } ]+ /;
is $r, 3, 'inside a group';

grammar G {
    token TOP {
        :my @l = [1, 2].map({ my $q = $_; $q * 2 });
        :my $c = {
            my $q = 1;    # don't stop here; or here }
            $q
        };
        a { $r = @l.join('-') ~ $c() }
    }
}
ok G.parse('a'), 'in a token, over several lines, with a comment';
is $r, '2-41', '... with its values';
