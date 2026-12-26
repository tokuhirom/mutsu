use Test;

# `$value does Enum(member)` gives the value the role of the enum.

plan 12;

enum Weekday <Sun Mon Tue>;
{
    my $n = 1; $n does Weekday(Tue);
    is $n, 1, 'the number stays what it is';
    is $n.Weekday, Tue, 'and has the member';
    ok $n.Tue, 'which it is';
    nok $n.Sun, 'and no other';
    is $n.^name, 'Int+{Weekday}', 'name';
}
{
    my $s = 'a'; $s does Weekday(Mon);
    is "$s {$s.Weekday}", 'a Mon', 'on a string';
}
is (1 but Weekday(Tue)).Weekday, Tue, 'but';
throws-like { my $n = 1; $n does Tue }, X::AdHoc, message => /"did you mean 'but'"/, 'the member itself is refused';
{ my $v = Weekday(Tue); dies-ok { my $n = 1; $n does $v }, 'also in a variable' }

enum Colour <red green>;
is (1.5 but Colour(1)).Colour, green, '`but` mixes in the member the call returns';
{ my $v = Tue; my $n = 1; $n does Weekday($v); is $n.Weekday, Tue, 'a member in a variable' }
throws-like { my $n = 1; $n does Weekday(2) }, X::TypeCheck::Assignment, 'a number is not a member';
