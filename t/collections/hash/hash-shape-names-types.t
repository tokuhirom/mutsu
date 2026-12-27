use Test;

# A hash shape is a type for each dimension, and a declaration takes one shape
# (#24967).

plan 35;

for 'my %h{}', 'my %h{ }', 'my %h{;}', 'my %h{1}', 'my %h{"a"}', 'my $x = Int; my %h{$x}',
    'my %h{Int|Str}', 'my %h{Str,Int}', 'my %h{Int if False}', 'my %h{my Int $x}',
    'my %h{FOO: Int}', 'my %h{use Test}', 'my %h{class ShapeA { }}', 'my %h{Str;1}',
    'my %h{Str;;Int}', 'my %h{1;Str}', 'my Int %h{}', 'my %{}', 'state %h{}',
    'class ShapeB { }; my %h{ShapeB::}', 'class { has %.h{} }', 'class { has %.h{1} }' -> $code {
    throws-like $code, X::Comp::AdHoc, message => 'Invalid hash shape; type expected', $code;
}

for 'my %h{Str}{Int}', 'my @a[2][3]', 'class { has %.h{Str}{Int} }',
    'class { has @.a[2][3] }' -> $code {
    throws-like $code, X::Comp::AdHoc, message => 'Multiple shapes not yet understood', $code;
}

for 'my %h{Int;}' => 'Int', 'my %h{(Int)}' => 'Int', 'my %h{Int(Str)}' => 'Int(Str)',
    'my %h{Array[Int]}' => 'Array[Int]', 'my %h{Int:D}' => 'Int:D' -> (:key($code), :value($type)) {
    is EVAL("$code; %h.keyof.^name"), $type, $code;
}

for 'my @a[]', 'my @a[] = 1, 2', 'Array.new(:shape(()))' -> $code {
    throws-like $code, X::NotEnoughDimensions, operation => 'create', got-dimensions => 0, $code;
}
is EVAL('my @a[;]; @a.elems'), 0, '[;] is no shape';
