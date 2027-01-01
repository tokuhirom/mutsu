unit class TokenWithAWhereClause;

our $text = '';

method tokenize() {
    return token (Str:D $text! where { $text.chars > 0 }) { $text };
}

method between() {
    return token ($from, $to where { $to.chars == 1 && $to ge 'a' }) { <?{ $from le $to }> . };
}
