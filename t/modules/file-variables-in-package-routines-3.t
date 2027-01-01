use Test;

# A routine of a module reads the variables of the file, not those of the block
# that calls it (#25924). Each block below is a program of its own.

my @got;
sub out(|c) { @got.push: c.list.map(*.gist).join }
plan 1;

my $z = 3;
class K { our sub d($p = $z) { $p }; our sub c { (-> { $z })() }; our sub e { EVAL q[$z] }; our sub m { (1,2).map({ $z + $_ }).join(",") }; our sub w($a where { $a != $z }) { "ok" }; our sub cw { (-> { $z++ })(); $z } }
sub d($p = $z) { $p }; sub c { (-> { $z })() }; sub e { EVAL q[$z] }; sub m { (1,2).map({ $z + $_ }).join(",") }; 
module L { our sub d($p = $z) { $p }; our sub c { (-> { $z })() }; our sub e { EVAL q[$z] }; our sub m { (1,2).map({ $z + $_ }).join(",") }; our sub w($a where { $a != $z }) { "ok" }; our sub cw { (-> { $z++ })(); $z } }
{ my $z = 600; out (K::d, K::c, K::e, K::m, (try K::w(600)), K::cw, $z); out (d, c, e, m); out (L::d, L::c, L::e, L::m, (try L::w(600)), L::cw, $z); }
out $z;

is-deeply @got, [
    '(3 3 3 4,5 ok 4 600)',
    '(4 4 2.718281828459045 5,6)',
    '(4 4 4 5,6 ok 5 600)',
    '5',
];
