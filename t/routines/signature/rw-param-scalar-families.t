use Test;

# An rw parameter aliases the caller's variable. The value must already
# have the right native representation, even when declared in the call.
plan 18;

for <int num str> -> $param {
    for <int num str> -> $arg {
        my $sub = 'my sub f(' ~ $param ~ ' $x is rw) { 1 }; ';
        my $decl = 'my ' ~ $arg ~ ' $v';
        my $variable = $decl ~ '; ' ~ $sub ~ 'f($v)';
        my $inline = $sub ~ 'f(' ~ $decl ~ ')';
        if $param eq $arg {
            is EVAL($variable), 1, "$param accepts a $arg variable";
            is EVAL($inline), 1, "$param accepts an inline $arg declaration";
        } else {
            dies-ok { EVAL $variable }, "$param refuses a $arg variable";
            dies-ok { EVAL $inline }, "$param refuses an inline $arg declaration";
        }
    }
}
