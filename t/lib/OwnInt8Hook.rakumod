# The same, handed out by an export hook (#24752).
my subset int8 of Int where -128 <= * <= 127;
sub EXPORT() { %( 'int8' => int8 ) }
