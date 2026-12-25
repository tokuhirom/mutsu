use Test;

# An `is` trait no `trait_mod:<is>` takes stops the compilation, whether or not
# its declaration would be reached (#23881).

plan 23;

sub refused($code, $message, $desc) {
    my $proc = run $*EXECUTABLE, '-e', "say 'ran'; $code", :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ok $out eq '' && $err.contains($message), $desc;
}
sub accepted($code, $desc) {
    my $proc = run $*EXECUTABLE, '-e', "$code; print 'ran'", :out, :err;
    my $out = $proc.out.slurp(:close);
    $proc.err.slurp(:close);
    is $out, 'ran', $desc;
}
sub unknown($name, $what) { "Can't use unknown trait 'is' -> '$name' in $what declaration." }

refused 'sub d($x) is foo { $x }', unknown('foo', 'sub'), 'a sub';
refused 'multi x(1) is foo { 3 }', unknown('foo', 'sub'), 'a multi candidate';
refused 'my $s = sub ($x) is foo { 1 }', unknown('foo', 'sub'), 'an anonymous sub';
refused 'my $s = method ($x) is foo { 1 }', unknown('foo', 'method'), 'an anonymous method';
refused 'class A { method d($x) is foo { $x } }', unknown('foo', 'method'), 'a method';
refused 'class A { submethod BUILD() is foo { } }', unknown('foo', 'submethod'), 'a submethod';
refused 'class A { has $.x is foo }', unknown('foo', 'an attribute'), 'an attribute';
refused 'sub d($x is foo) { }', unknown('foo', 'a parameter'), 'a parameter';
refused '-> $x is foo { }', unknown('foo', 'a parameter'), 'a parameter of a pointy block';
refused 'if 0 { sub d() is Foo { 1 } }', unknown('Foo', 'sub'), 'in a block that never runs';
refused 'use Test; sub d() is foo { }', unknown('foo', 'sub'), 'Test brings no such trait';
refused 'multi sub trait_mod:<is>(Routine $r, :$bar!) { }; sub d() is foo { }',
    unknown('foo', 'sub'), 'nor does a handler of another trait';
refused 'sub d() is native { * }', "Did you forget 'use NativeCall'?", 'a trait of NativeCall without it';
refused 'sub d() is test-assertion { 1 }', "Did you forget 'use Test'?", 'and one of Test';
refused 'class A is Int is Int { }', "Package 'A' already has parent 'Int'", 'a parent named twice';

accepted 'multi sub trait_mod:<is>(Routine $r, :$foo!) { }; sub d() is foo { }', 'a handler in the program';
accepted '{ multi sub trait_mod:<is>(Routine $r, :foo($f)!) { }; sub d() is foo { } }', 'one in a block';
accepted 'multi sub trait_mod:<is>(Routine $r, *%n) { }; sub d() is foo { }', 'one that takes any name';
accepted 'sub d() is rw is pure is nodal is hidden-from-backtrace { my $ = 1 }', 'core traits';
accepted 'use Test; sub d() is test-assertion { 1 }', 'the trait of Test';
accepted 'class Plain { }; multi trait_mod:<is>(Routine:D $r, Plain) { }; sub d() is Plain { }',
    'a type as the trait';
accepted 'role R { }; class A does R { }; class B is A does R { }', 'a role composed again';

{
    my $error;
    try { EVAL 'sub d($x is foo) { }'; CATCH { default { $error = $_ } } }
    is-deeply ($error.^name, $error.type, $error.subtype, $error.declaring),
        ('X::Comp::Trait::Unknown', 'is', 'foo', 'a parameter'), 'the exception in an EVAL';
}
