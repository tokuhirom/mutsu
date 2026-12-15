use Test;

# A CATCH (or CONTROL) block in a package/module/class body handles an
# exception thrown by that body's own statements, with or without a BEGIN
# that splits the body at compile time (#22352).

plan 6;

my @seen;

package P1 { die "p1"; CATCH { default { @seen.push: .message } } }
is @seen[*-1], 'p1', 'package body CATCH handles its die';

package P2 { BEGIN { 1 }; die "p2"; CATCH { default { @seen.push: .message } } }
is @seen[*-1], 'p2', 'package body CATCH handles its die after a BEGIN';

module M1 { die "m1"; CATCH { default { @seen.push: .message } } }
is @seen[*-1], 'm1', 'module body CATCH handles its die';

class C1 { die "c1"; CATCH { default { @seen.push: .message } } }
is @seen[*-1], 'c1', 'class body CATCH handles its die';

class C2 { BEGIN { 1 }; die "c2"; CATCH { default { @seen.push: .message } } }
is @seen[*-1], 'c2', 'class body CATCH handles its die after a BEGIN';

package P3 {
    my $p = 3;
    BEGIN { 1 };
    our sub g { $p }
    die "p3";
    CATCH { default { @seen.push: .message ~ g() } }
}
is @seen[*-1], 'p33', 'CATCH in a split package body sees its lexicals';
