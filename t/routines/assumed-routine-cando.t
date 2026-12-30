use Test;

# #25715: `.cando` of an `.assuming` routine asks for what is left to pass.

plan 9;

sub two($a, Str $b) { }
my &rest = &two.assuming(1);
is &rest.cando(\('b')).elems, 1, 'the argument that is left';
is &rest.cando(\(1)).elems, 0, '... of another type';
is &rest.cando(\(1, 'b')).elems, 0, 'the arguments of the original routine are too many';
is &rest.cando(\()).elems, 0, 'none are too few';

sub named($a, $b, :$c!) { }
my &hole = &named.assuming(*, 2);
is &hole.cando(\(1, :c)).elems, 1, 'a hole before an assumed argument';
is &hole.cando(\(1)).elems, 0, 'a required named argument is still required';

sub one($a) { }
is &one.assuming(1).cando(\()).elems, 1, 'nothing is left';
is &one.assuming(1).cando(\(1)).elems, 0, '... and nothing more is taken';

sub many(*@a) { }
is &many.assuming(1).cando(\(1, 2)).elems, 1, 'a slurpy parameter takes more';
