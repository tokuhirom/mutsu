# The `:FIELDS` interface of User::pwent and its like: calling a routine sets
# the variables the module exports. No package declaration, as there.
our $field is export(:FIELDS);
our Int $number is export(:FIELDS) = 3;
our @list is export(:FIELDS);

sub fill($value) is export(:FIELDS) {
    $field  = $value;
    $number = $value.chars;
    @list   = $value.comb;
}

sub field-inside() is export(:FIELDS) { $field }
