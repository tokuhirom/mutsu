use Test;

# The text of a backtrace names a block by the nearest frame that encloses it
# in the source, and leaves out the routine the block was handed to (#23911).

plan 17;

sub f(&c) { c() }

# The names of the lines, up to the test's own code.
sub names(&code) {
    my $text = '';
    {
        code();
        CATCH { default { $text = .backtrace.Str } }
    }
    my @names = $text.lines.map({
        .subst(/^ \s+ in \s /, '').subst(/ \s+ at \s .* /, '').trim
    });
    my $own = @names.first({ $_ eq 'sub names' }, :k);
    @names[^($own // @names.elems)].join(', ')
}

sub g1 { f { die 'x' } }
is names(&g1), 'sub g1', 'a block handed to a sub is named by the sub it is written in';
sub g2 { f { f { die 'x' } } }
is names(&g2), 'block, sub f, sub g2', 'a block in a block';
sub g3 { my $b = { die 'x' }; f $b }
is names(&g3), 'sub g3', 'a block kept in a variable';
sub g4 { my &h = { die 'x' }; h() }
is names(&g4), 'sub g4', 'a block called where it was written';
sub thrower { die 'x' }
sub g5 { f { thrower } }
is names(&g5), 'sub thrower, sub g5', 'a sub called by the block';
sub g6 { sub h { f { die 'x' } }; h }
is names(&g6), 'sub h, sub g6', 'a nested sub';
sub g7 { f { sub h { die 'x' }; h } }
is names(&g7), 'sub h, sub g7', 'a sub declared in the block';
sub g8($n) { f { $n ?? g8($n - 1) !! die 'x' } }
is names({ g8(2) }).comb('sub g8').elems, 3, 'recursion through the block';
nok names({ g8(2) }).contains('sub f'), 'and the called routine is in none of the lines';
sub g9 { f -> { die 'x' } }
is names(&g9), 'sub g9', 'a pointy block';
sub g10 { f sub { die 'x' } }
is names(&g10), 'sub, sub f, sub g10', 'a sub without a name is a routine: listed as itself';
sub k(&d) { f { d() } }
sub g11 { k { die 'x' } }
is names(&g11), 'sub g11', 'a block handed on by another block';
sub maker { -> { die 'x' } }
sub g12 { f maker() }
is names(&g12), 'block <unit>', 'a block whose maker has returned';

class A {
    method m(&c) { c() }
    method n { self.m({ die 'x' }) }
}
is names({ A.n }).split(', ')[0], 'method n', 'a block handed to a method';

{
    sub at-line { f {
        die 'x'
    } }
    my $line;
    { at-line; CATCH { default { $line = .backtrace.Str.lines[0] } } }
    is $line.comb(/\d+/).tail, $?LINE - 4, "the line is the block's, not that of the call";
}

{
    my @lines;
    { f { die 'x' }; CATCH { default { @lines = .backtrace.Str.lines } } }
    nok @lines.first(/'sub f'/).defined, 'a block of the mainline is named by the mainline';
    my @subnames;
    { f { die 'x' }; CATCH { default { @subnames = .backtrace.list.map(*.subname) } } }
    ok @subnames.first('f').defined, 'the list of frames still has the routine';
}
