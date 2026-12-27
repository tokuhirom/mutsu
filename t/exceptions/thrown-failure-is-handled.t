use v6;
use Test;

# A Failure that throws, whichever operation made it throw, is handled from
# then on.

sub failing { fail "x" }

my @throwing =
    '+ 1'       => -> $f { $f + 1 },
    '== 1'      => -> $f { $f == 1 },
    '~ "a"'     => -> $f { $f ~ "a" },
    'x 2'       => -> $f { $f x 2 },
    'prefix +'  => -> $f { +$f },
    'prefix ~'  => -> $f { ~$f },
    'interpolation' => -> $f { "$f" },
    'sqrt'      => -> $f { sqrt($f) },
    '.uc'       => -> $f { $f.uc };

plan 2 * @throwing + 2;

for @throwing -> (:key($name), :value(&code)) {
    my $failure = failing;
    my $message;
    { code($failure); CATCH { default { $message = .message } } }
    is $message, "x", "$name throws the exception of the Failure";
    ok $failure.handled, "$name leaves the Failure handled";
}

{
    my $failure = failing;
    nok $failure.handled, 'asking an untouched Failure does not handle it';
    nok $failure.defined, 'a Failure is not defined';
}
