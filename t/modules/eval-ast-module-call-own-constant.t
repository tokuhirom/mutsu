use lib 't/lib';
use MONKEY-SEE-NO-EVAL;
use experimental :rakuast;
use Test;

plan 2;

# Under `EVAL(... .AST)`, a loaded module's routine reads its own constant,
# not the importer's same-named one, on its first call and on the cached
# ones after it (#22856).
my $src = q:to/END/;
    constant LABEL = 'importer-label';
    use ToplevelMarkersUnit;
    (ToplevelMarkersUnit::label() xx 3).join(',')
    END
is EVAL($src.AST), 'unit-label,unit-label,unit-label', 'qualified call under EVAL of an AST';
is EVAL($src), 'unit-label,unit-label,unit-label', 'same under a string EVAL';
