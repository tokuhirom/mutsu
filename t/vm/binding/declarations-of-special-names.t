use Test;

# Declarations of names that no code can use, and where their errors point.
plan 22;

for (
    'sub f(@!, @!) { }' => '@!', 'sub f(&!, &!) { }' => '&!', 'sub f(@/, @/) { }' => '@/',
    'sub f(@!, (@!)) { }' => '@!', '-> %!, %! { }' => '%!', 'my ($a, @!, @!)' => '@!',
) {
    throws-like .key, X::Redeclaration, symbol => .value, .key;
}
lives-ok { EVAL 'sub f(@!, %!, &!, @/) { }' }, 'different ones are no redeclaration';
lives-ok { EVAL 'my ($a, &!); my ($b, @!) = 1, 2' }, 'nor are two lists';

throws-like 'my ($a, &!) = 1, 2', X::TypeCheck::Assignment, 'a listed `&!` takes code only';

my $negation = 'Negation metaoperator not followed by valid infix';
throws-like 'my @!;', X::Comp, message => /$negation/, 'my @!';
throws-like 'state &! = 1;', X::Comp, message => /$negation/, 'state &!';
throws-like 'my %!;', X::Syntax::Perl5Var, 'my %!';
throws-like 'our @!;', X::Comp, message => /"anonymous 'our' scoped"/, 'our @!';

sub place($code, $pre) {
    try EVAL $code;
    is $!.pre, $pre, "the place of the error of '$code'";
}
place 'my $a; { $a = 1; my $a; }', 'my $a; { $a = 1; my ';
place 'my $a; { $a = 1; state Int $a = 3; }', 'my $a; { $a = 1; state Int ';
place 'my $a; { $a = 1; my ($b, $a); }', 'my $a; { $a = 1; my ($b, ';
place 'constant X = 1; constant X = 2;', 'constant X = 1; constant X = 2';
place 'constant @x = 1; constant @x = 2; 3', 'constant @x = 1; constant @x = 2';

sub warned($code) {
    run($*EXECUTABLE, '-e', $code, :out, :err).err.slurp(:close)
}
like warned('if 0 { my $.a }'), /'Useless generation of accessor method in mainline'/,
    'a worry about an accessor in the mainline, though it does not run';
like warned('my ($a, @.b)'), /"'my method b'"/, 'a listed one';
is warned('class A { my $.a; my ($b, @.c) }'), '', 'none in a class';
is warned('module M { class A { my $.a } }'), '', 'none in a class of a module';
