unit module ConstantsOfOneValue; constant KV = 66;
# Terms that hold the value the file's constant holds, beside an enum key.
module Keyed {
    enum E (KV => 87);
    class Own { has $.a = (-> \KV { ("a" ~~ /a { make KV }/).made }(66)) }
    class Other { has $.a = (-> \KV { ("a" ~~ /a { make KV }/).made }(65)) }
    class Key { has $.a = ("a" ~~ /a { make KV }/).made }
    our sub evaluated { do { my constant KV = 66; EVAL "KV" } }
}
# The default of a class whose package declares the term, beside one that
# declares it itself.
class Within {
    my \KV = 67;
    class M { has $.a = KV; has $.b = do { my \KV = 68; ("a" ~~ /a { make KV }/).made } }
}
# A default that writes to the module's variable through a term.
module Writes {
    my $n = 5; my \COUNT = $n;
    class M { has $.a = COUNT++ }
    our sub n { $n }
}
class Plain { has $.a = KV; has $.b = [KV, KV + 1] }
our sub plain { Plain.new }
