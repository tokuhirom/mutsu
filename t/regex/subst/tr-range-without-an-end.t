use v6;
use Test;

# A range in a `tr` needs a character on either side of its `..`.

plan 18;

my $left  = 'Range missing start character on the left';
my $right = 'Range missing stop character on the right';

sub refused($code, $message) {
    throws-like $code, X::Comp::AdHoc, message => / $message /, $code;
}

refused 'my $s = "a"; $s ~~ tr/../x/', $left;
refused 'my $s = "a"; $s ~~ tr/..c/x/', $left;
refused 'my $s = "a"; $s ~~ tr/ ..c/x/', $left;
refused 'my $s = "a"; $s ~~ tr/a..b..c/x/', $left;
refused 'my $s = "a"; $s ~~ tr/.../x/', $left;
refused 'my $s = "a"; $s ~~ tr/a/..x/', $left;
refused 'my $s = "a"; $s ~~ TR/../x/', $left;
refused 'my $s = "a"; $s ~~ tr/a../x/', $right;
refused 'my $s = "a"; $s ~~ tr/a.. /x/', $right;
refused 'my $s = "a"; $s ~~ tr/a/x../', $right;
refused 'my $s = "a"; $s ~~ tr{a..}{x}', $right;

throws-like 'my $s = "a"; $s ~~ tr/\n-b/x/', X::Obsolete, 'a hyphen after an escape is a range';

sub changed($text is copy, &change) {
    change($text);
    $text
}

is changed('B',   { $_ ~~ tr/\x[41]..\x[43]/a..c/ }), 'b', 'a range of escapes';
is changed('a.c', { $_ ~~ tr/\.\./x/ }), 'axc', 'escaped dots are characters';
is changed('a.c', { $_ ~~ tr/a./xy/ }), 'xyc', 'one dot is a character';
is 'a.c'.trans('..' => 'x'), 'axc', '.trans takes any text';
is changed('a-c', { $_ ~~ tr/a-/xy/ }), 'xyc', 'a hyphen at the end is a character';
is changed('b-c', { $_ ~~ tr/a..c-/x/ }), 'xxx', 'a hyphen after a range is a character';
