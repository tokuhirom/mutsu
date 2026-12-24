use Test;

# https://github.com/tokuhirom/mutsu/issues/23397
# A positional subscript is a number: a store under a string that is none
# fails instead of making a Hash.

plan 12;

sub refused(&code, $what) {
    throws-like &code, X::Str::Numeric, $what;
}

{
    my $x;
    refused { $x["a"] = 1 }, 'a store into an undefined scalar';
    nok $x.defined, '... leaves it undefined';
    refused { $x["a"]++ }, 'an increment';
    refused { $x["a"][0] = 1 }, 'a chained store';
    refused { $x["a"]<b> = 1 }, 'a chained store under a key';
    my $key = "zz";
    refused { $x[$key] = 1 }, 'a key in a variable';
    nok $x.defined, '... and none of them store';
    $x["1"] = 5;
    is-deeply $x, [Any, 5], 'a numeric string is an index';
}

{
    my @x = 1, 2;
    refused { @x["a"] = 1 }, 'a store into an array';
    refused { @x["a"] += 1 }, 'an op-assignment';
    is-deeply @x, [1, 2], '... leaves it alone';
}

{
    my $x;
    sub store { $x["a"] = 1 }
    refused { store }, 'a captured variable';
}
