use Test;

# A has-scoped method that no class takes is worth a worry (#24685).

plan 32;

sub worries(Str $code) {
    my $run = run $*EXECUTABLE, '-e', $code, :out, :err;
    $run.out.slurp(:close);
    my $err = $run.err.slurp(:close).words.join(' ');
    $err.match(/'Useless declaration of a has-scoped method in ' (.*?) '. Did you mean ' \' (.*?) \' '?'/, :g)
        .map({ "$_[0]: $_[1]" }).join('; ')
}

is worries('method m { }'), 'the mainline: my method m', 'a method in the mainline';
is worries('submethod m { }'), 'the mainline: my method m', 'a submethod';
is worries('token x { a }'), 'the mainline: my method x', 'a token';
is worries('rule x { a }'), 'the mainline: my method x', 'a rule';
is worries('regex x { a }'), 'the mainline: my method x', 'a regex';
is worries('proto token x {*}'), 'the mainline: my method x', 'a proto token';
is worries('proto method m {*}; multi method m { }'),
    'the mainline: my method m; the mainline: my method m', 'a proto and its candidate, each';
is worries('method !m { }'), 'the mainline: my method m', 'a private method is named without its "!"';
is worries('sub f { method m { } }'), 'the mainline: my method m', 'in a sub';
is worries('if True { method m { } }'), 'the mainline: my method m', 'in a block';
is worries('my $m = method m { 3 }'), 'the mainline: my method m', 'as a term';
is worries('my $r = token x { a }'), 'the mainline: my method x', 'a token as a term';
is worries('sub f($r) { }; f regex x:sym<a> { a }'), 'the mainline: my method x:sym<a>', 'a regex as an argument';
is worries('EVAL "method m \{ }"'), 'the mainline: my method m', 'in an EVAL';
is worries('class A { method b { EVAL "method m \{ }" } }; A.b'), 'the mainline: my method m',
    'in an EVAL of a method';
is worries('module M { method m { } }'), 'a module: my method m', 'in a module';
is worries('unit module M; method m { }'), 'a module: my method m', 'in a unit module';
is worries('package P { method m { } }'), 'a package: my method m', 'in a package';
is worries('class A { module B { method m { } } }'), 'a module: my method m', 'in a module of a class';
is worries('module M { class A { method m { } }; method n { } }'), 'a module: my method n',
    'beside a class of a module';

is worries('my method m { }; our method n { }; my $m = anon method o { }'), '', 'a scope declarator says where it goes';
is worries('my regex x { a }; my proto token y {*}; my multi method z { }'), '', '... also before proto and multi';
is worries('my $m = method { 3 }'), '', 'a method without a name';
is worries('class A { method m { } }; role R { method m { } }; grammar G { token x { a } }'), '',
    'packages that take methods';
is worries('class A { sub f { method m { } }; method a { method b { } } }'), '', '... at any depth';
is worries('use MONKEY-TYPING; augment class Int { method zz { } }'), '', 'an augmented class';
is worries('class A { EVAL "method m \{ }" }'), '', 'an EVAL in the body of a class';
is worries('no worries; method m { }'), '', '"no worries" silences it';
is worries('method m { }; no worries'), '', '... also from behind it';
is worries('my $r = my token x { a }; my $s = token { a }'), '', 'a token term with a scope or without a name';

throws-like 'use fatal; method m { }; 1', X::Useless::Declaration, name => 'm', where => 'the mainline';
throws-like 'use fatal; module M { token t { a } }; 1', X::Useless::Declaration, name => 't', where => 'a module';
