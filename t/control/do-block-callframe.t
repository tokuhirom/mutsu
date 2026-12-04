use Test;

plan 6;

# A `do { ... }` written in the source is a Raku block, and so a callframe: a
# backtrace taken inside it shows an anonymous block frame above the routine
# that runs it, at the line of the throw, and the routine's frame at the line
# the block started on (#19244). Each expected value is rakudo 2026.11's.

sub frames($ex) {
    $ex.backtrace.list.grep({ !.file.starts-with('SETTING::') })
        .map({ "{.subname}:{.line}" }).join(' ')
}

sub p { do {
    die "x" } }
try { p(); CATCH { default {
    like frames($_), /^ ':16 p:15 '/, 'a do block frame sits above its routine';
} } }

class C {
    method !priv { do {
        die "y" } }
    method pub { self!priv }
}
try { C.pub; CATCH { default {
    like frames($_), /^ ':23 priv:22 pub:24 '/, 'inside a private method';
} } }

# The frame does not outlive the block, however it is left.
sub leaves-early { do { return 5 } }
is leaves-early(), 5, 'return out of a do block';
my @r;
for ^4 { @r.push: do { last if $_ == 2; $_ * 2 } }
is @r, (0, 2), 'last out of a do block';
sub after-do { my $v = do { 1 }; die "z" }
try { after-do(); CATCH { default {
    like frames($_), /^ 'after-do:36 '/, 'no block frame is left behind after the do';
} } }

# A desugared block (a parenthesised statement group) is no frame.
sub grouped { my $v = (1; die "w") }
try { grouped(); CATCH { default {
    like frames($_), /^ 'grouped:42 '/, 'a statement group is no block frame';
} } }
