unit module NearerPackageEnum;
# An enum of a package against terms of its name from farther out.
module A {
    enum EE (KV => 87);
    class M {
        has $.a = ("a" ~~ /a { make KV }/).made;
        has $.b = KV;
        method m { ("a" ~~ /a { make KV }/).made }
        method s { my $s = "a"; $s ~~ s/a { make KV }/{ KV }/; $s }
        method p(\KV) { ("a" ~~ /a { make KV }/).made }
    }
    our sub f { ("a" ~~ /a { make KV }/).made }
    our sub g { my \KV = 66; ("a" ~~ /a { make KV }/).made }
    our sub h { (-> \KV { -> { ("a" ~~ /a { make KV }/).made } })(65)() }
}
module B { class In { use NearerPackageEnumConst; our sub s { KV } } }
