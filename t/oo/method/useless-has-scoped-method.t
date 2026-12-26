use Test;

# A method or regex declared where no class takes it is worth a worry. It
# passed without a word, though the declaration does nothing.

plan 25;

sub worries(Str $code) {
    my $file = $*TMPDIR.add("useless-has-{$*PID}-{(^1e9).pick}.raku");
    LEAVE .unlink with $file;
    $file.spurt: $code;
    my $proc = run $*EXECUTABLE, $file, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

sub place(Str $errors) {
    $errors.lines.join(' ').subst(/\s+/, ' ', :g).match(/'has-scoped method ' (.*?) ' at '/)[0].Str
}

for <method submethod token regex rule> -> $declarator {
    my $errors = worries("$declarator foo \{ 1 \}");
    is place($errors), "in the mainline. Did you mean 'my method foo'?", "a $declarator in the mainline";
}

ok worries("say 1;\nmulti method foo \{ 1 \}").contains('------> multi method <HERE>foo'), 'the name is marked';
is worries("method foo \{ 1 \}\nmethod bar \{ 1 \}").comb('Useless declaration').elems, 2, 'each is listed';

is place(worries('module M { method foo { 1 } }')), "in a module. Did you mean 'my method foo'?", 'in a module';
is place(worries('package P { token foo { a } }')), "in a package. Did you mean 'my method foo'?", 'in a package';
is place(worries("unit module M;\nmethod foo \{ 1 \}")), "in a module. Did you mean 'my method foo'?", 'in a unit module';
is place(worries('class A { package P { method foo { 1 } } }')), "in a package. Did you mean 'my method foo'?",
    'in a package of a class';
is place(worries('my $m = method foo { 1 }')), "in the mainline. Did you mean 'my method foo'?", 'as a value';
is place(worries('sub f { method foo { 1 } }')), "in the mainline. Did you mean 'my method foo'?", 'in a routine';

my @quiet =
    'my method foo { 1 }',
    'my token foo { a }',
    'my $m = method { 1 }',
    'my $m = anon method foo { 1 }',
    'class A { method foo { 1 } }',
    'role R { method foo { 1 } }',
    'grammar G { token foo { a } }',
    "unit class A;\nmethod foo \{ 1 \}",
    "unit role R;\nmethod foo \{ 1 \}",
    'my $c = class { method foo { 1 } }',
    'my $c = 5 but role { method foo { 1 } }',
    'use MONKEY-TYPING; augment class Int { method foo { 1 } }';

for @quiet -> $code {
    is worries($code), '', "no worry: {$code.lines.join(' ')}";
}
