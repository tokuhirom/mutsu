unit module ConstantsBesideEnums; our constant KV = 66;
# The enum of `Own` is nearer than the constant of the file.
module Own {
    enum E (KV => 87);
    role R { method made { ("a" ~~ /a { make KV }/).made } }
    class M { has $.made = ("a" ~~ /a { make KV }/).made }
    our sub made { ("a" ~~ /a { make KV }/).made }
    # A term of a package inside is nearer still.
    module In { my \KV = 42; our sub made { ("a" ~~ /a { make KV }/).made };
        class M { has $.made = ("a" ~~ /a { make KV }/).made } }
}
module Sigilless { my \KV = 58; class M { has $.started = (start { KV }).result } }
