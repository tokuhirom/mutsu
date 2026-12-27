use v6;
use Test;

# A `"..."` atom of a rule reads the rule's parameters.

plan 14;

{
    my regex t($a) { "$a" }
    is ~("xb" ~~ /<t("b")>/), 'b', 'a `my regex` with a parameter';
    is ~("xb" ~~ /<&t("b")>/), 'b', 'called as <&t(...)>';
}

{
    my $r = regex ($a) { "$a" };
    is ~("xb" ~~ /<&$r("b")>/), 'b', 'an anonymous regex';
}

grammar G {
    token positional { <single("b")> <single("c")> }
    token single($a)    { "$a" }
    token block      { <braces("b")> }
    token braces($a) { "{$a}" }
    token named      { <by-name(:a("b"))> }
    token by-name(:$a) { "$a" }
    token default    { <defaulted> }
    token defaulted($a = "b") { "$a" }
    token slurpy     { <list("b", "c")> }
    token list(*@a)  { "@a[1]" "@a[0]" }
    token nested     { <outer("b")> }
    token outer($a)  { "$a" <single("c")> "$a" }
    token start($a)  { "$a" }
    method via-method { self.single("b") }
    token quote      { <single("a'b")> }
    token captured   { <after(:a("b"))> }
    token after(:$a) { (.) {} "$a$0" }
    token declared   { <with-my(:a("b"))> }
    token with-my(:$a) { :my $q = "z"; "$a$q" }
}

is ~G.parse("bc", :rule<positional>), 'bc', 'each call has its own value';
is ~G.parse("b", :rule<block>), 'b', 'a block in the atom';
is ~G.parse("b", :rule<named>), 'b', 'a named parameter';
is ~G.parse("b", :rule<default>), 'b', 'a default value';
is ~G.parse("cb", :rule<slurpy>), 'cb', 'elements of a slurpy parameter';
is ~G.parse("bcb", :rule<nested>), 'bcb', 'a call between two atoms';
is ~G.parse("b", :rule<start>, args => ("b",)), 'b', 'the start rule';
is ~G.parse("b", :rule<via-method>), 'b', 'a rule called as a method';
is ~G.parse("a'b", :rule<quote>), "a'b", 'a value with a quote in it';
is ~G.parse("xbx", :rule<captured>), 'xbx', 'a parameter beside a capture';
is ~G.parse("bz", :rule<declared>), 'bz', 'a parameter beside a variable of the pattern';
