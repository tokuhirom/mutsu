use Test;

# A `fail` returns a Failure from the routine it is written in, past a `try`
# or `CATCH` on the way. Only the block of a `try { }` (which is `use fatal`)
# makes it an exception. Once that routine has ended, it is one as well.

plan 15;

sub statement { try fail 'x'; 5 }
isa-ok statement(), Failure, '`try fail` returns from the routine';
sub do-block { try do { fail 'x' }; 5 }
isa-ok do-block(), Failure, '`try do { fail }` returns from the routine';
sub method-form { try X::AdHoc.new(payload => 'x').fail; 5 }
isa-ok method-form(), Failure, '`try $exception.fail` returns from the routine';
sub block { try { fail 'x' }; 5 }
is block(), 5, 'a `fail` in the block of a `try` is caught';
sub code-value { my &f = &fail; try { f('x') }; 5 }
is code-value(), 5, '`fail` called through a code value is caught';

sub in-react { react { whenever Supply.from-list(1) { fail 'x' } }; 5 }
isa-ok in-react(), Failure, 'a `fail` in a `whenever` returns from the routine';
sub react-in-try { try react { whenever Supply.from-list(1) { fail 'x' } }; 5 }
isa-ok react-in-try(), Failure, '... past a `try` around the `react`';
sub react-return { react { whenever Supply.from-list(1) { return 7 } }; 5 }
is react-return(), 7, 'as a `return` does';

sub inner { my @a = gather { take 1; fail 'x' }; 5 }
isa-ok inner(), Failure, 'a `fail` in a `gather` read by its routine returns from it';

sub late { gather { take 1; fail 'x' } }
sub reads-late { try { late().eager; 1 }; $!.^name }
is reads-late(), 'X::AdHoc', 'a `fail` in a `gather` read later is an exception';
sub lazy-late { lazy gather { fail 'x' } }
sub reads-lazy { try { lazy-late().eager; 1 }; $!.message }
is reads-lazy(), 'x', '... also in a lazy one';

sub mapped { (1, 2).map({ fail 'x' }) }
{
    my $seq = mapped();
    try { $seq.eager }
    is $!.message, 'x', 'a `fail` in a `.map` block read later is an exception';
}
sub mapped-try { (1, 2).map({ try fail 'x' }) }
{
    my $seq = mapped-try();
    lives-ok { $seq.eager }, 'a `try` in the block catches it';
}

sub closure { -> { try fail 'x'; 3 } }
is closure()(), 3, 'a `try` in a returned closure catches it';
sub calls-closure { closure()() }
is calls-closure(), 3, '... also when another routine calls it';
