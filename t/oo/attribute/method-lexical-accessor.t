use Test;

plan 8;

class SharedAccessor {
    has $.value is rw;

    method update($new) {
        my $.value = $new;
        [$.value, $!value]
    }

    multi method select(Int $new) {
        my $.selected = $new + 1;
    }
}

my $first = SharedAccessor.new(value => 1);
my $second = SharedAccessor.new(value => 2);

is $first.value.WHAT, Any, 'the lexical accessor is installed before the method runs';
is-deeply $first.update(5), [5, 1], 'initialization writes the lexical and leaves the private attribute alone';
is $second.value, 5, 'the accessor exposes the same lexical on another instance';
is-deeply $second.update(7), [7, 2], 'the initializer runs on each call with its own arguments';
is $first.value, 7, 'later initialization is visible to the original instance';
is SharedAccessor.value, 7, 'the class accessor reads the same lexical';
is $first.select(10), 11, 'the declaration yields its initializer in tail position';
is $second.selected, 11, 'a multi method installs the same kind of accessor';
