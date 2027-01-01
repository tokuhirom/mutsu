# `if $s ~~ /.../` in a routine that never reads `$/` answers only whether it
# matched (#22733). The calls repeat so that the compiled bodies run too.
# The TAP is printed by hand: `use Test` keeps some bodies from being compiled.
my $n = 0;
my $failed = 0;
sub check($got, $want, $what) {
    $n++;
    if $got eqv $want {
        say "ok $n - $what";
    }
    else {
        $failed++;
        say "not ok $n - $what";
        say "# got {$got.raku}, wanted {$want.raku}";
    }
}
sub repeated(&code) {
    my $first = code();
    for ^2500 {
        my $again = code();
        return "changed from {$first.raku} to {$again.raku}" unless $again eqv $first;
    }
    $first
}

class S {
    has $.s is rw = 'abc';
    has $.n = 0;
    method yes { so $!s ~~ /b/ }
    method no { so $!s ~~ /x/ }
    method not-match { $!s !~~ /b/ }
    method bang { !($!s ~~ /x/) }
    method question { ?($!s ~~ /b/) }
    method branch { if $!s ~~ /b/ { 'y' } else { 'n' } }
    method early { return 1 if $!s ~~ /^ab/; 2 }
    method tern { $!s ~~ /c$/ ?? 'end' !! 'no' }
    method both { if $!s ~~ /a/ && $!s ~~ /c/ { 1 } else { 0 } }
    method either { if $!s ~~ /x/ || $!s ~~ /c/ { 1 } else { 0 } }
    method neither { unless $!s ~~ /x/ { 'none' } }
    method anchored { so $!s ~~ /^ b/ }
    method classes { so $!s ~~ /^ <[a..c]>+ $/ }
    method groups { so $!s ~~ /(a) [ b | x ] $<c>=(.)/ }
    method markers { so $!s ~~ /a <( b )> c/ }
    method folded { so $!s ~~ /:i B/ }
    method unmarked { so $!s ~~ /:m á/ }
    method number { so $!n ~~ /0/ }
    method arg($x) { so $x ~~ /b/ }
    method after-store($v) { $!s = $v; so $!s ~~ /b/ }
    method zero { if $!s ~~ /b/ { "0" } else { "1" } }
    # These read the match.
    method zero-read { if $!s ~~ /a(.)/ { "0" ~ $0 } else { "1" } }
    method value { $!s ~~ /b/ }
    method stored { my $m = $!s ~~ /b./; ~$m }
    method slash { if $!s ~~ /b./ { ~$/ } else { 'none' } }
    method capture { if $!s ~~ /a(.)/ { ~$0 } else { 'none' } }
    method named { if $!s ~~ /a$<x>=(.)/ { ~$<x> } else { 'none' } }
    method in-block { if $!s ~~ /b/ { (1,).map({ ~$/ }).join } else { 'none' } }
    method in-string { if $!s ~~ /c/ { "<$/>" } else { 'none' } }
    method pre { if $!s ~~ /b/ { $/.prematch ~ '|' ~ $/.postmatch } else { 'none' } }
    method evals { if $!s ~~ /b/ { EVAL('~$/') } else { 'none' } }
    method or-value { my $r = $!s ~~ /b/ || 3; ~$r }
    method or-returned { $!s ~~ /b./ || 3 }
    method or-truth { if $!s ~~ /b/ || $!s ~~ /x/ { 1 } else { 0 } }
    method both-value { my $r = $!s ~~ /a/ && $!s ~~ /c/; ~$r }
}
my $o = S.new;
for :yes(True), :no(False), :not-match(False), :bang(True), :question(True),
    :branch<y>, :early(1), :tern<end>, :both(1), :either(1), :neither<none>,
    :anchored(False), :classes(True), :groups(True), :markers(True),
    :folded(True), :unmarked(True), :number(True),
    :stored<bc>, :slash<bc>, :capture<b>, :named<b>, :in-block<b>,
    :in-string('<c>'), :pre('a|c'), :both-value<c> -> $p {
    my $m = $p.key;
    check repeated({ $o."$m"() }), $p.value, $m;
}
check (repeated { $o.yes }), True, 'yes, by its name';
check (repeated { $o.branch }), 'y', 'branch, by its name';
check (repeated { $o.tern }), 'end', 'tern, by its name';
check (repeated { $o.groups }), True, 'groups, by its name';
check (repeated { $o.markers }), True, 'markers, by its name';
check (repeated { $o.number }), True, 'a number as the subject';
check (repeated { $o.slash }), 'bc', '$/ read in the branch';
check (repeated { $o.capture }), 'b', '$0 read in the branch';
check (repeated { ~$o.value }), 'b', 'the match as the value';
check (repeated { $o.zero }), '0', 'a literal spelled like a capture';
check (repeated { $o.zero-read }), '0b', 'that literal beside the capture';
check (repeated { $o.or-value }), 'b', 'the true left side of || as a value';
check (repeated { ~$o.or-returned }), 'bc', 'the true left side of || returned';
check (repeated { $o.or-truth }), 1, '|| asked for its truth';
check $o.evals, 'b', 'an EVAL reads $/';

# Another subject after the body has settled.
check (repeated { $o.arg('xbx') }), True, 'a Str argument';
check $o.arg('xyz'), False, 'a Str argument that does not match';
check $o.arg(<b c>), True, 'a List argument';
check $o.arg(42), False, 'an Int argument';
check $o.arg('a' x 5000 ~ 'b'), True, 'a long argument';
check (quietly $o.arg(Str)), False, 'a type object';
check (repeated { $o.after-store('abc') }), True, 'the attribute just stored';
check $o.after-store('xyz'), False, 'the attribute just stored, no match';

# The caller's own `$/` stays its own.
'keep' ~~ /ee/;
$o.yes for ^2500;
check ~$/, 'ee', q{a method's match leaves its caller's $/ alone};

sub word($s) { return 'word' if $s ~~ /^ \w+ $/; return 'num' if $s ~~ /^ '-' \d+ $/; 'other' }
check (repeated { word('abc') ~ word('-12') ~ word('- -') }), 'wordnumother', 'a sub';

say "1..$n";
exit $failed ?? 1 !! 0;
