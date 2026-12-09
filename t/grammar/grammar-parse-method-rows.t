use Test;

# ADR-11276 §9.222: `Grammar.parse`, `.subparse` and `.parsefile` are found
# through `Grammar`'s rows, which the method table names; the dispatcher no
# longer matches the three names itself. Expectations are rakudo 2026.11's.

plan 12;

grammar G {
    token TOP { \d+ }
}

is G.parse('42').Str, '42', 'parse on the type object';
is G.new.parse('7').Str, '7', 'parse on an instance';
is G.subparse('12ab').Str, '12', 'subparse stops where TOP does';
nok G.parse('12ab'), 'parse needs the whole text';

my $m = 'parse';
is G."$m"('99').Str, '99', 'parse through a dynamic name';
$m = 'subparse';
is G."$m"('5x').Str, '5', 'subparse through a dynamic name';

{
    my $file = $*TMPDIR.add("grammar-parse-rows-$*PID.txt");
    $file.spurt('123');
    LEAVE $file.unlink;
    is G.parsefile($file).Str, '123', 'parsefile reads the file';
    $m = 'parsefile';
    is G."$m"($file.Str).Str, '123', 'parsefile through a dynamic name';
}

grammar Own {
    token TOP { \w+ }
    method parse($text, *%opts) { 'own:' ~ $text }
}
is Own.parse('abc'), 'own:abc', "a grammar's own parse wins";

grammar Deferring {
    token TOP { \w+ }
    method parse($text, *%opts) { callsame }
}
is Deferring.parse('xyz').Str, 'xyz', "callsame reaches Grammar's row";

{
    my $text = 'proxied';
    my $p := Proxy.new(FETCH => -> $ { $text }, STORE => -> $, $ { });
    grammar W { token TOP { \w+ } }
    is W.parse($p).Str, 'proxied', 'a Proxy argument is read, not parsed as itself';
}

class NotAGrammar { }
throws-like { NotAGrammar.parse('x') }, X::Method::NotFound,
    'a class that is not a grammar has no parse';
