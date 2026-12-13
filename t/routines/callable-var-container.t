use Test;

# A `my &f` variable is a Scalar container whose `.of` is Callable (or the
# parameterized `Callable[T]`); a routine declaration or a readonly `&`
# parameter has no container, so `.VAR` is the routine itself (#21610).

plan 14;

my &f;
is &f.VAR.^name, 'Scalar', 'my &f is a Scalar container';
is &f.VAR.of.raku, 'Callable', 'its .of is Callable';
is &f.VAR.of.of.raku, 'Mu', "and Callable's .of is Mu";
is &f.VAR.default.raku, 'Callable', 'its .default is Callable';
is &f.VAR.name, '&f', 'its .name is the variable';

my Int &g;
is &g.VAR.of.raku, 'Callable[Int]', 'my Int &g: .of is Callable[Int]';
is &g.VAR.of.of.raku, 'Int', 'whose .of is Int';

my &k = sub { 2 };
is &k.VAR.^name, 'Scalar', 'an assigned &k is a Scalar too';
sub read-k { &k.VAR.^name }
is read-k(), 'Scalar', 'also read from a closure';

sub h { 1 }
is &h.VAR.^name, 'Sub', 'a sub declaration has no container';
is &h.VAR.name, 'h', '.VAR.name is the sub name';
my sub ls { 3 }
is &ls.VAR.^name, 'Sub', 'a my sub declaration neither';

sub takes(&cb) { &cb.VAR.^name }
is takes(sub { }), 'Sub', 'a readonly & parameter has no container';
is (-> &q { &q.VAR.^name })(sub { }), 'Sub', 'a pointy & parameter neither';
