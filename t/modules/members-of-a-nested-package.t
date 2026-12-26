use Test;
use MONKEY-SEE-NO-EVAL;

# Inside a package, the members of a package nested in it are found by its
# short name, also after `unit module` (#24694).
plan 12;

# A `unit module` has to be a program's own.
sub answers($code, $expected, $name) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $proc.out.slurp(:close);
    $proc.err.slurp(:close);
    is $out.chomp, $expected, $name;
}

answers 'unit module Foo; module In { our $v = 3; our constant Z = 9 }; print $In::v, In::Z', '39',
    'a scalar and a constant';
answers 'unit module Foo; module In { our @v = 3, 4; our %h = a => 1 }; print @In::v, %In::h<a>', '3 41',
    'an array and a hash';
answers 'unit module Foo; class In { our $v = 3; our constant Z = 9 }; print $In::v, In::Z', '39',
    'members of a class';
answers 'unit module Foo; module In { our $v = 3 }; sub f { $In::v }; class K { method m { $In::v } }; print f, K.m',
    '33', 'read in a sub and in a method';
answers 'unit module Foo; module In { our $v = 3; our sub g { $v } }; $In::v = 4; $In::v++; print $In::v, $Foo::In::v, In::g()',
    '555', 'a write reaches the variable of the package';
answers 'unit module Foo; module In { our @v = 1 }; @In::v.push(4); @In::v[2] = 5; print @Foo::In::v',
    '1 4 5', 'a write to an element does too';
answers 'unit module Foo; module In { module Deep { our $v = 3 } }; $In::Deep::v = 8; print $Foo::In::Deep::v',
    '8', 'two levels down';

EVAL 'module First { module In { our $v = 1 }; $In::v = 2 }';
is EVAL('module Second { module In { our $v = 3 }; $In::v = 7; our sub get { $In::v } }; Second::get()'), 7,
    'a unit writes the package of its own module';
is $::('First::In::v'), 2, '... and leaves the one of another module alone';

module Blk {
    module In { our $v = 3; our constant Z = 9; }
    our sub get { $In::v }
    our sub set { $In::v = 7 }
    our sub z($z = In::Z) { $z }
}
is Blk::z(), 9, 'a constant in a module with a block';
Blk::set();
is Blk::get(), 7, 'a sub called from outside writes and reads the variable';
is $Blk::In::v, 7, '... of the nested package';
