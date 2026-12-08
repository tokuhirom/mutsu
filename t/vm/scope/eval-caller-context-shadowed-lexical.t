use Test;

plan 14;

my $x = 5;
sub plain($n) { EVAL q{$x}, :context(CALLER::) }
sub inner { my $x = 9; my &keep = { $x }; plain(1) }
is inner(), 9, 'a caller lexical shadows the unit lexical in an explicit EVAL context';

my &eval-ref = &EVAL;
sub inner-ref { my $x = 11; my &keep = { $x }; eval-ref(q{$x}) }
is inner-ref(), 11, 'the EVAL code reference uses its caller context';

sub read-context($code) { my $context = CALLER::; EVAL $code, :context($context) }
sub through-helper {
    my $x = 13;
    my &keep = { $x };
    read-context(q{$x})
}
is through-helper(), 13, 'a context captured before an intervening call keeps its lexical scope';

sub assign-context($code) { my $context = CALLER::; EVAL $code, :context($context) }
sub write-shadow {
    my $x = 17;
    my &keep = { $x };
    assign-context(q{$x = 19});
    $x, keep()
}
my ($written, $captured) = write-shadow();
is $written, 19, 'a context assignment writes its caller lexical';
is $captured, 19, 'a closure captured before EVAL observes the same write';
is $x, 5, 'a context write does not change the shadowed unit lexical';

sub reject-helper-lexical {
    my $context = CALLER::;
    my $helper = 27;
    EVAL q{$helper}, :context($context)
}
sub caller-without-helper {
    my $x = 23;
    my &keep = { $x };
    reject-helper-lexical()
}
throws-like { caller-without-helper() }, X::Undeclared,
    'lexicals of the EVAL helper are not visible through the selected caller context';

my $X = 5;
sub uppercase-scalar { EVAL q{$X}, :context(CALLER::) }
sub uppercase-scalar-caller { my $X = 9; my &keep = { $X }; uppercase-scalar() }
is uppercase-scalar-caller(), 9, 'an uppercase scalar uses the selected context';

my @X = 5;
sub uppercase-array { EVAL q{@X[0]}, :context(CALLER::) }
sub uppercase-array-caller { my @X = 9; my &keep = { @X[0] }; uppercase-array() }
is uppercase-array-caller(), 9, 'an uppercase array uses the selected context';

my %X = a => 5;
sub uppercase-hash { EVAL q{%X<a>}, :context(CALLER::) }
sub uppercase-hash-caller { my %X = a => 9; my &keep = { %X<a> }; uppercase-hash() }
is uppercase-hash-caller(), 9, 'an uppercase hash uses the selected context';

my &X = { 5 };
sub uppercase-code { EVAL q{&X()}, :context(CALLER::) }
sub uppercase-code-caller { my &X = { 9 }; my &keep = { &X() }; uppercase-code() }
is uppercase-code-caller(), 9, 'an uppercase code lexical uses the selected context';

{
    my $str = '';
    throws-like q{$str ~= 'x'; die 'e'}, Exception,
        'a selected mainline lexical remains visible inside Test.throws-like';
    is $str, 'x', 'an EVAL write reaches the selected mainline lexical slot';
}
{
    class Foo { }
}
throws-like q{my $foo = 10; say $Foo}, X::Undeclared,
    'a class from an exited block does not declare a same-named scalar';
