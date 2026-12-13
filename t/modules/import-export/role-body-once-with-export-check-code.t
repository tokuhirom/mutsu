# With check code queued by an imported module's `sub EXPORT`, a class that
# composes an imported role runs its attribute trait and the role body once,
# trait first, as rakudo composes the class once (#21526).
#
# Plain TAP, no `use Test`: the shape needs the class to follow the unit's
# leading imports with nothing else around it.
use lib 't/lib';
use OrdRoleBodyOnce;
use QueueCheckCode;

class C does OrdRoleBodyOnce { has $.x is ord(1); }

say '1..1';
my $got = @*ORD-LOG.join(' | ');
say ($got eq 'trait 1 | body for C' ?? 'ok' !! 'not ok'),
    ' 1 - trait and role body each run once, trait first';
say "# got: $got" unless $got eq 'trait 1 | body for C';
