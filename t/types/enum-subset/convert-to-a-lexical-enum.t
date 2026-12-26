use Test;

# Converting to a `my enum` uses its name as it is written, without the
# declaration's site.
plan 5;

{
    my enum Day <Mon Tue>;
    my $today = 'Today' but Day(Day::Tue);
    is Day($today).key, 'Tue', 'the value mixed in';
    my $convert = { Day($today) };
    is $convert().key, 'Tue', '... in a closure';
    is Day(9).exception.message, "No value '9' found in enum Day", 'the message for no value';
    is Day(9).exception.type.^name, 'Day', '... and its type';
    sub coerced(Day() $day) { $day.key }
    is coerced(1), 'Tue', 'a coercing parameter';
}
