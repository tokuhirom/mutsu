use Test;

# Rakuish::Chart::Gnuplot: in `unit module M`, `class Backend::Plot does
# Backend` where `Backend` is a role another module exported. The class is
# `M::Backend::Plot`; a later `Backend::Plot` in that module names it, not a
# member of the role's own package (#22448).

plan 3;

use lib $?FILE.IO.parent(3).add('lib').Str;
use ClassUnderImportedRole::Registry;
use ClassUnderImportedRole::Plot;

is plot-class-name(), 'ClassUnderImportedRole::Plot::Backend::Plot', 'the class lives under the declaring module';
is backend-names().join(','), 'plot', 'the module registered an instance of it';
ok make-plot() ~~ Backend, 'the class does the imported role';
