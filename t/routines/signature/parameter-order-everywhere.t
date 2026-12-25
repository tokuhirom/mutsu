use Test;

# The order of parameters is checked wherever a signature is written (#23877).

my @refused =
    'sub (:$d, $e) {}'          => 'required parameter $e after named',
    'sub ($a?, $b) {}'          => 'required parameter $b after optional',
    'sub ($a = 1, $b) {}'       => 'required parameter $b after optional',
    'sub (*@a, $b) {}'          => 'required parameter $b after variadic',
    'sub (|c, $b) {}'           => 'required parameter $b after variadic',
    'sub (*%h, $b) {}'          => 'required parameter $b after variadic',
    'sub (:$a, $b?) {}'         => 'optional positional parameter $b after named',
    'method (*@a, $b) {}'       => 'required parameter $b after variadic',
    'my $c = :(:$d, $e)'        => 'required parameter $e after named',
    'sub ($x (:$d, $e)) {}'     => 'required parameter $e after named',
    '-> $x (*@a, $e) {}'        => 'required parameter $e after variadic';

plan @refused + 4;

for @refused {
    throws-like .key, X::Parameter::WrongOrder, .key, message => /"Cannot put $(.value) parameters"/;
}

lives-ok { EVAL 'sub (*%h, :$b) {}' }, 'a named parameter after a slurpy hash';
lives-ok { EVAL 'sub (:$a, *@b) {}' }, 'a slurpy after a named parameter';
lives-ok { EVAL 'sub (*@a, *@b) {}' }, 'two slurpies';
lives-ok { EVAL ':($a?, *@b, :$c, *%d)' }, 'a literal in order';
