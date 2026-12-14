use Test;

plan 6;

# A method call is a frame of its own in a `callframe` walk, named after the
# method, and its caller's frame keeps the caller's line (#21640).

sub walk {
    (callframe(1), callframe(2), callframe(3)).map({ .line ~ ':' ~ .code.name }).List
}

class C {
    method m { walk() }
    method n { self.m }
}

sub via-n {
    C.new.n
}
sub via-m {
    C.new.m
}

my @n = via-n();
is @n[0], '13:m', 'the innermost method frame is the method';
is @n[1], '14:n', 'the calling method is its own frame';
is @n[2], '18:via-n', 'the sub that called the method keeps its own line';

my @m = via-m();
is @m[0], '13:m', 'a method called from a sub';
is @m[1], '21:via-m', '... and the sub frame above it';

# LogP6's shape: a walk from inside a method reached through `>>.`
# finds the routine that called the logger.
class Piece { method show { my $f; for 1..20 { $f = callframe($_) // last; last if $f.code.name eq 'logger-user' }; $f.code.name } }
class Writer { has @.p = Piece.new; method write { @!p>>.show } }
sub logger-user { Writer.new.write }
is logger-user()[0], 'logger-user', 'a hyper-invoked method sees the frames above its caller';
