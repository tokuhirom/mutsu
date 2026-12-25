use Test;

# What sprintf refuses names the arguments and the format; `%5%` pads a
# percent sign; `.chrs` refuses text that is no number (#24077).

plan 43;

sub message(&code) {
    my $result = try code();
    with $! { return .message }
    $result ~~ Failure ?? $result.exception.message !! "none: $result"
}

# --- the message of a refused argument
is message({ sprintf("%d", "a") }),
    qq[Directive \%d not applicable for value of type Str\n(("a",).IterationBuffer) in format '\%d'],
    'one short argument';
is message({ sprintf("%d", "abc") }),
    qq[Directive \%d not applicable for value of type Str\n(("abc",).IterationBu...) in format '\%d'],
    'a longer one is cut';
is message({ sprintf("%s %d", "x", "abc") }),
    qq[Directive \%d not applicable for value of type Str (("x",\n"abc").Iterati...) in format '\%s \%d'],
    'two arguments';
is message({ sprintf("%d\n%s", "abc", "x") }),
    qq[Directive \%d not applicable for value of type Str (("abc",\n"x").Iterati...) in format '\%d \%s'],
    'a newline of the format is a space';
is message({ sprintf("%f", 1+2i) }),
    qq[Directive \%f not applicable for value of type Complex\n((<1+2i>,).IterationB...) in format '\%f'],
    'a Complex';
is message({ "abc".fmt("%d") }), 'Directive d not applicable for value of type Str', '.fmt says less';
is message({ <a b>.fmt("%d") }), 'Directive d not applicable for value of type Str', '.fmt of a list too';
is message({ %(a => "b").fmt("%s %d") }),
    qq[Directive \%d not applicable for value of type Str (("a",\n"b").Iteration...) in format '\%s \%d'],
    '.fmt of a hash is that of its pairs';

# --- %u
throws-like { sprintf("%u", -1) }, X::Str::Sprintf::Directives::BadType, 'a negative %u';
throws-like { sprintf("%u", -1.5) }, X::Str::Sprintf::Directives::BadType, 'a negative Rat';
throws-like { sprintf("%u", "-3") }, X::Str::Sprintf::Directives::BadType, 'a negative Str';
throws-like { sprintf("%u", -(2**70)) }, X::Str::Sprintf::Directives::BadType, 'a big negative Int';
is sprintf("%u", -0.5), '0', 'which truncates to 0';
is sprintf("%u|%u", 3.7, "4"), '3|4', 'a positive %u';

# --- %5%
is sprintf("%5%|%-5%|%05%"), '    %|%    |0000%', 'a percent sign in a field';
is sprintf("%+%|% %|%#%|"), '%|%|%|', 'with flags';
is sprintf("%*%|%s", 5, "a"), '    %|a', 'with a * width';
is 5.fmt("%5%|%d"), '    %|5', 'in .fmt';
throws-like { sprintf("%.3%|") }, X::Str::Sprintf::Directives::Unsupported, 'a precision';
throws-like { sprintf('%1$%|') }, X::Str::Sprintf::Directives::Unsupported, 'an index';

# --- .chrs
like message({ "a".chrs }), /'base-10 number must begin with valid digits'/, '"a".chrs';
like message({ "65 66".chrs }), /'trailing characters after number'/, '"65 66".chrs';
like message({ ("a", 65).chrs }), /'base-10 number must begin with valid digits'/, 'in a list';
is "65".chrs ~ <66 67>.chrs ~ (68, "69").chrs, 'ABCDE', 'numeric strings';

# --- substr-rw out of range
{
    my $s = "abc";
    is message({ substr-rw($s, 5, 1) = "x" }),
        'Start argument to substr out of range. Is: 5, should be in 0..3; use *-5 if you want to index relative to the end',
        'past the end';
    is message({ $s.substr-rw(-1, 1) = "x" }),
        'Start argument to substr out of range. Is: -1, should be in 0..3; use *-1 if you want to index relative to the end',
        'before the start';
    is $s, 'abc', 'nothing is written';
    my $n = 12345;
    is $n.substr-rw(1, 2), '23', 'a number is read as text';
}

# --- mod
is message({ +(7 mod 0) }), 'Attempt to divide 7 by zero using div', '7 mod 0';
is message({ +(7.5 mod 0) }), 'Attempt to divide 7.5 by zero using div', '7.5 mod 0';
is message({ +(7 % 0) }), 'Attempt to divide 7 by zero using %', '7 % 0';

# --- a pair as a key
is (1..2).classify({ $_ => "x" }).gist, '{(1 => x) => [1], (2 => x) => [2]}', 'classify';
is :{ (a => 1) => 2 }.gist, '{(a => 1) => 2}', 'an object hash';
is ((a => 1) => 2).gist, '(a => 1) => 2', 'a pair';
{
    class Own { method gist { 'own' } }
    is :{ (a => 1) => Own }.gist, '{(a => 1) => own}', 'beside a value with a gist of its own';
}

# --- .raku of a combining mark no character carries
is "\x[AD]\x[301]".raku, "\"\x[AD]" ~ '\x[301]"', 'after a soft hyphen';
is "a\x[200B]\x[301]b".raku, "\"a\x[200B]" ~ '\x[301]b"', 'after a zero width space';
is "a\x[301]".raku, "\"a\x[301]\"", 'after a letter';

# --- DateTime.new
throws-like { DateTime.new(2024, 1, 1, :hour(5)) }, X::Multi::NoMatch, 'a date and an :hour';
is DateTime.new("2024-01-01T00:00:00Z", :hour(5)).Str, '2024-01-01T00:00:00Z', 'a string and an :hour';
like message({ DateTime.new(0, :hour(5)) }), /^ 'Unexpected named parameter `hour` passed.'/, 'an epoch and an :hour';
like message({ DateTime.new(now, :day(5)) }), /^ 'Unexpected named parameter `day` passed.'/, 'an Instant and a :day';
throws-like { DateTime.new(Date.new(2024, 1, 1), :hour(5)) }, X::Multi::NoMatch, 'a Date and an :hour';
