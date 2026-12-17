use Test;

# Rakuish::Chart::Gnuplot: in `unit module M`, `class Backend::Plot does
# Backend` where `Backend` is a role another module exported. The class is
# `M::Backend::Plot`; a later `Backend::Plot` in that module names it, not a
# member of the role's own package (#22448). A file-scope `my constant` in
# the module must not turn `does Backend` into the module's own `M::Backend`
# namespace, which `class Backend::Chart` vivifies (#22496).

plan 5;

use lib $?FILE.IO.parent(3).add('lib').Str;
use ClassUnderImportedRole::Registry;
use ClassUnderImportedRole::Plot;
use ClassUnderImportedRole::Chart;

is plot-class-name(), 'ClassUnderImportedRole::Plot::Backend::Plot', 'the class lives under the declaring module';
is backend-names().join(','), 'plot,chart', 'both modules registered an instance';
ok make-plot() ~~ Backend, 'the class does the imported role';
is chart-width(), 60, 'the module with a `my constant` loads';
ok chart-does-role(), 'its class does the imported role';
