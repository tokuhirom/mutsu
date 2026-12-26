use v6;
use Test;

# Each `but`/`does` application is a level of the `.^mro`.

plan 7;

role R { }
role S { }
sub names(Mu $x) { $x.^mro.map(*.^name).join(" ") }

is names((5 but R) but S), 'Int+{R}+{S} Int+{R} Int Cool Any Mu', "two applications";
ok ((5 but R) but S).^mro[1] === (5 but R).WHAT, "... the inner level is the type of the first";
is names(5 but (R, S)), 'Int+{R,S} Int Cool Any Mu', "two roles in one application";
is names((5 but R) but R), 'Int+{R}+{R} Int+{R} Int Cool Any Mu', "the same role again";
is names(((5 but R) but S) but R),
    'Int+{R}+{S}+{R} Int+{R}+{S} Int+{R} Int Cool Any Mu', "... after another one";

sub typed(--> Int) { 1 }
is names(&typed), 'Sub+{Callable[Int]} Sub Routine Block Code Any Mu', "a sub with a return type";
is names(sub { }), 'Sub Routine Block Code Any Mu', "a plain sub";
