use Test;
use MONKEY-SEE-NO-EVAL;

# Code an EVAL string calls sees the unit's own frame as its `CALLER::`, which
# has none of the calling scope's lexicals. `EVAL` puts one frame between the
# two; `.EVAL` and `EVALFILE`, which call `EVAL`, put two (#23341).

plan 21;

my $d is dynamic = 42;
my $*t = 43;

sub depths {
    (CALLER::<$d>, CALLER::CALLER::<$d>, CALLER::CALLER::CALLER::<$d>,
     CALLER::CALLER::CALLER::CALLER::<$d>).map({ $_ // 'none' }).join(' ')
}
sub caller-d($x) { CALLER::<$d> // 'none' }

is EVAL('depths()'), 'none none 42 none', 'a routine called by EVAL';
is 'depths()'.EVAL, 'none none none 42', 'a routine called by .EVAL';
is EVAL('caller-d(3)'), 'none', 'with an argument';
is EVAL('my $y; caller-d(3)'), 'none', 'the unit declares another variable';

my $own = '(CALLER::<$d>, CALLER::CALLER::<$d>, CALLER::CALLER::CALLER::<$d>).map({ $_ // "none" }).join(" ")';
is EVAL($own), 'none 42 none', 'the mainline of an EVAL';
is $own.EVAL, 'none none 42', 'the mainline of an .EVAL';

my $file = $*TMPDIR.add("mutsu-caller-evalfile-$*PID.raku");
$file.spurt: 'depths()';
is EVALFILE($file.absolute), 'none none none 42', 'EVALFILE';
$file.unlink;

is EVAL('my $d is dynamic = 7; depths()'), '7 none 42 none', 'the unit declares the variable';
is EVAL('if 1 { my $d is dynamic = 7; caller-d(1) }'), 7, 'in a block';
is EVAL('my $d is dynamic = 7; if 1 { depths() }'), '7 none 42 none', 'around a block';
is EVAL('sub w { depths() }; w()'), 'none none none 42', 'a routine of the unit in between';
is EVAL('sub w { my $d is dynamic = 8; depths() }; w()'), '8 none none 42',
    'which declares the variable';
is 'EVAL "depths()"'.EVAL, 'none none none none', 'an EVAL in an .EVAL';

sub caller-t { CALLER::<$*t> // 'none' }
is EVAL('caller-t()'), 'none', 'a twigil name is not in the frame either';
is EVAL('my $*t = 3; caller-t()'), 3, 'unless the unit declares it';
sub dynamic-t { $*t }
is EVAL('dynamic-t()'), 43, 'the dynamic lookup still finds it';
sub dynamic-d { DYNAMIC::<$d> // 'none' }
is EVAL('dynamic-d()'), 42, 'so does DYNAMIC::';

sub caller-topic { CALLER::<$_> // 'none' }
$_ = 5;
is EVAL('caller-topic()'), 'none', 'the topic is not in the frame';
sub short-form { $CALLER::d // 'none' }
is EVAL('short-form()'), 'none', '$CALLER::d';

sub set-d { CALLER::<$d> = 5 }
try EVAL 'set-d()';
is $d, 42, 'an assignment does not reach the calling scope';

sub direct { caller-d(1) }
sub holder { my $d is dynamic = 9; caller-d(1) }
is holder, 9, 'a call without EVAL still reads its caller';
