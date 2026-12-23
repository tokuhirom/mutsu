use Test;

# Arguments given to a type that takes none are refused when the declaration
# is compiled, and a smiley goes before the type arguments, not after them.

plan 27;

for 'my List[Int] $a'            => 'List',
    'my List[Int()] $a'          => 'List',
    'my Seq[Int] $a'             => 'Seq',
    'my Int[Str] $a'             => 'Int',
    'my Range[Int] @a'           => 'Range',
    'our Date[Int] $a'           => 'Date',
    'my Array[List[Int]] $a'     => 'List',
    'class { has List[Int] $.a }' => 'List',
    'sub (--> List[Int]) { }'    => 'List',
    'my subset S of List[Int]'   => 'List',
    'my class C { }; my C[Int] $a' => 'C',
    'my class C { }; my class D is C[Int] { }' => 'C',
    'my sub f { my List[Int] $a }' => 'List' -> (:key($code), :value($type)) {
    throws-like { EVAL $code }, X::NotParametric,
        message => / ^ "$type cannot be parameterized" /, $code;
}

for 'my Array[Int] $a',
    'my Array:D[Int] $a = Array[Int].new',
    'my Hash[Int, Str] $a',
    'my Set[Int] $a',
    'my role List[::T] { }; my List[Int] $a',
    'sub (Array[Int]() $x) { }' -> $code {
    lives-ok { EVAL $code }, $code;
}

for 'my Array[Int]:D $a = Array[Int].new' => 'Malformed my',
    'state Array[Int]:U $a'               => 'Malformed state',
    'class { has Hash[Int]:D $.a = Hash[Int].new }' => 'Malformed has'
    -> (:key($code), :value($message)) {
    throws-like { EVAL $code }, X::Syntax::Malformed, message => / ^ $message /, $code;
}

for 'sub (Array[Int]:D $x) { }',
    'my (Hash[Int]:U $x) := (Hash[Int],)',
    'sub (--> Array[Int]:D) { }',
    '-> Array[Int]:D $x { }',
    'class { method m(:$a, Array[Int]:D :$x) { } }' -> $code {
    throws-like { EVAL $code }, X::Parameter::InvalidType,
        message => / "Invalid typename '" <[DU]> "' in parameter declaration" /, $code;
}
