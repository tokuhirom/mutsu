use Test;

# A role mixed into a type object (`Int but R`) leaves a type object: in
# string context it is "" with the uninitialized-value warning, which names
# the composed type `Int+{R}` (#20654). Checked against raku 2026.11.

plan 14;

role R { }

sub warned(&code) {
    my @warnings;
    my $result = do {
        CONTROL { when CX::Warn { @warnings.push: .message.lines.head; .resume } }
        code();
    };
    ($result, @warnings.join("|"))
}

my $t = Int but R;

{
    my ($r, $w) = warned { ~$t };
    is $r, '', 'prefix ~ is the empty string';
    is $w, 'Use of uninitialized value $t of type Int+{R} in string context.',
        'prefix ~ names the variable and the composed type';
}
{
    my ($r, $w) = warned { "[$t]" };
    is $r, '[]', 'interpolation contributes nothing';
    is $w, 'Use of uninitialized value $t of type Int+{R} in string context.',
        'interpolation names the variable and the composed type';
}
{
    my ($r, $w) = warned { $t.Str };
    is $r, '', '.Str is the empty string';
    like $w, /'of type Int+{R} in string context.'/, '.Str names the composed type';
}
{
    my ($r, $w) = warned { $t.Stringy };
    is $r, '', '.Stringy is the empty string';
    like $w, /'of type Int+{R} in string context.'/, '.Stringy names the composed type';
}
{
    my ($r, $w) = warned { "a" ~ $t };
    is $r, 'a', 'infix ~ contributes nothing';
    is $w, 'Use of uninitialized value of type Int+{R} in string context.',
        'infix ~ names the composed type';
}

role S { method Str { 's!' } }
my $s = Int but S;
is-deeply ($s.Str, ~$s, "$s"), ('s!', 's!', 's!'),
    'a composed Str still answers for the type object';

is (5 but R).Str, '5', 'a mixed defined value stringifies as itself';
is ~("x" but R), 'x', 'prefix ~ of a mixed Str is the Str';

{
    my ($r, $w) = warned { ~(Any but R) };
    is $w, 'Use of uninitialized value of type Any+{R} in string context.',
        'an Any type object names Any+{R}';
}
