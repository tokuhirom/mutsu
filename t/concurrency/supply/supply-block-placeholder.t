use v6;
use MONKEY-SEE-NO-EVAL;
use Test;

# The block of a `supply` takes no signature, so a placeholder in it is refused
# when the program is compiled, as in a `do` or `react` block (#24021).

plan 14;

sub refused(Str $code, Str $placeholder) {
    throws-like { EVAL $code }, X::Placeholder::Block, :$placeholder, $code;
}

refused 'supply { @_ }; 1', '@_';
refused 'my $s = supply { emit $^a }; 1', '$^a';
refused 'sub f { supply { @_ } }; 1', '@_';
refused 'sub f { supply { %_ } }; 1', '%_';
refused 'sub f { supply { $^a } }; 1', '$^a';
refused 'sub f { supply { emit $:n } }; 1', '$:n';
refused 'class A { method m { supply { @_ } } }; 1', '@_';

# What a construct with a signature takes is its own.
is-deeply supply { if 5 { emit @_.elems } }.list, (1,), 'the block of an `if` in a supply';
is-deeply supply { emit $_ for (1, 2).map: { $^a * 2 } }.list, (2, 4), 'a closure in a supply';

# A variable of the routine around can be read.
sub count { my $n = @_.elems; supply { emit $n + @_.elems } }
is-deeply count(1, 2).list, (4,), 'the routine has read @_ already';
sub named(*@_) { supply { emit @_[0] } }
is-deeply named(7, 8).list, (7,), 'a written *@_';
sub bare { supply emit @_.elems }
is-deeply bare(1, 2, 3).list, (3,), 'a supply without a block reads those of the routine';
sub positional { supply emit $^a }
is-deeply positional(4).list, (4,), '... and its `$^a`';
is-deeply { supply emit @_.elems }(1, 2).list, (2,), '... also in a block';
