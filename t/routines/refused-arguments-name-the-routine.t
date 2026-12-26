use v6;
use Test;

# The backtrace of a call whose arguments do not bind starts in the routine
# called, whether it has a name or not.

plan 13;

sub frames(&code) {
    CATCH { default { return .backtrace.list.grep({ !.is-setting && !.is-hidden }).map({ .subtype ~ ':' ~ (.subname || '-') }).head } }
    code();
    'no error';
}

sub named(:$x) { }
sub both($a, :$x) { }
is frames({ named(|{ :3y }) }), 'sub:named', 'an unexpected named argument';
is frames({ named(:3y) }), 'sub:named', 'written out';
is frames({ both(3, :y) }), 'sub:both', 'after a positional';
is frames({ &named(:y) }), 'sub:named', 'called as a value';

my &none = sub { };
my &one = sub ($x) { };
my &int = sub (Int $x) { };
is frames({ one() }), 'sub:-', 'too few for an anonymous sub';
is frames({ one(1, 2) }), 'sub:-', 'too many';
is frames({ one(1, :y) }), 'sub:-', 'an unexpected named one';
is frames({ none(1) }), 'sub:-', 'a sub without parameters';
is frames({ (sub ($x) { })() }), 'sub:-', 'called on the spot';
is frames({ [1, 2].map(sub ($a, $b, $c) { }).eager }), 'sub:-', 'called by .map';

my &method = method ($x) { };
is frames({ method(1) }), 'method:-', 'an anonymous method';

my $block = -> $x { };
throws-like { $block() }, Exception, 'a pointy block', message => /'Too few positionals'/;

sub caller-of($code) { $code() }
is frames({ caller-of(&one) }), 'sub:-', 'called from another sub';
