use v6;
use Test;

# What the argument of a trait dies of is reported as it is, not as the
# X::Comp::BeginTime of a BEGIN (#25215).

plan 11;

sub report($code) {
    run($*EXECUTABLE, '-e', $code, :err).err.slurp(:close).lines.grep(*.chars).join('|')
}

for 'class Foo { has ' => '$.x is default(die "boom") }',
    'class Foo { has ' => '@.x is default(1 + die "boom") }',
    'class Foo { has $.a; has ' => '$.x is default(0 || die "boom") }',
    'role Foo { has ' => '$.x is default(die "boom") }',
    'class Foo { has ' => '$.x is required(die "boom") }' {
    is report(.key ~ .value),
        "===SORRY!=== Error while compiling -e|boom|at -e:1|------> {.key}<HERE>{.value}",
        "{.key}{.value}";
}
like report('class Foo { has $.x is default(X::AdHoc.new(payload => 5).throw) }'), /'-e|5|at -e:1'/,
    'the payload of an exception that is thrown';

for 'my $q is default(die "boom")',
    'my @q is default(1 + die "boom")',
    'sub f { my $q is default(die "boom") = 1 }' {
    is report($_), '===SORRY!===|boom', $_;
}

like report('class Foo { has $.x is default(BEGIN die "boom") }'),
    /'An exception X::AdHoc+{X::Comp} occurred while evaluating a BEGIN:|boom'/,
    'a BEGIN in the argument reports its own';
like report('BEGIN die "boom"'),
    /'An exception X::AdHoc+{X::Comp} occurred while evaluating a BEGIN:|boom'/,
    'as does one anywhere else';
