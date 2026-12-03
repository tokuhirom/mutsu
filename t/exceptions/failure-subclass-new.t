use Test;

# A class derived from Failure inherits `Failure.new($exception)` and builds an
# instance of itself, with its own methods and the Failure's exception and
# behaviour (#20062). As in rakudo, `Failure.new` creates the object directly:
# no BUILD/TWEAK or attribute default of the subclass runs, and a named
# argument is ignored. `bless` runs them.

plan 23;

my @tweaked;
class F is Failure {
    has $.tag = 'default';
    submethod TWEAK { @tweaked.push: 'F' }
    method extra { 'mine' }
}

{
    my $f = F.new(X::AdHoc.new(payload => 'p'));
    is $f.^name, 'F', 'F.new builds an F';
    ok $f ~~ F, 'it is an F';
    ok $f ~~ Failure, 'and a Failure';
    nok $f.tag.defined, 'Failure.new applies no attribute default';
    is @tweaked.elems, 0, 'and runs no TWEAK';
    is $f.extra, 'mine', 'its own method answers on an unhandled Failure';
    nok $f.handled, 'it starts unhandled';
    isa-ok $f.exception, X::AdHoc, 'the positional exception is kept';
    is $f.exception.message, 'p', 'with its message';
    nok $f.defined, 'it is undefined';
    ok $f.handled, '.defined handles it';
}

{
    my $f = F.new('a string');
    is $f.exception.message, 'a string', 'a non-exception payload is wrapped in X::AdHoc';
}

{
    my $f = F.new;
    isa-ok $f.exception, X::AdHoc, 'no argument gives an X::AdHoc';
}

{
    my $f = F.new(X::AdHoc.new(payload => 'q'), tag => 'given');
    nok $f.tag.defined, 'a named argument is ignored by Failure.new';
}

throws-like { F.new(X::AdHoc.new(payload => 'sunk')).sink }, X::AdHoc,
    message => 'sunk', 'sinking an unhandled F throws its exception';

{
    my $kept = do with F.new(X::AdHoc.new(payload => 'w')) { 'kept' } else { 'dropped' };
    is $kept, 'dropped', 'with skips an F';
}

{
    my $f = F.bless(exception => X::AdHoc.new(payload => 'b'));
    is $f.^name, 'F', 'bless with an exception builds an F';
    is $f.exception.message, 'b', 'with that exception';
    is $f.tag, 'default', 'and the attribute default';
    is @tweaked.elems, 1, 'and its TWEAK ran';
}

class G is Failure {
    method new($msg) { self.bless(exception => X::AdHoc.new(payload => "G: $msg")) }
}

is G.new('x').exception.message, 'G: x', 'a user new in the subclass wins';

class H is Failure {
    method exception { 'overridden' }
}

is H.new(X::AdHoc.new(payload => 'h')).exception, 'overridden',
    'a subclass method overrides the Failure one';

{
    my $f = Failure.new(X::AdHoc.new(payload => 'plain'));
    is $f.^name, 'Failure', 'Failure.new still builds a Failure';
}
