use Test;

# `say`, `put` and `note` to a user object end the text with its `nl-out`.

plan 5;

class Trap {
    has $.text = '';
    method print(*@a) { $!text ~= @a.join; True }
}
class Bar is Trap { method nl-out { '|' } }

{ my $o = Bar.new; { my $*OUT = $o; say 1; put 2; print 3 }; is $o.text, '1|2|3', 'say and put' }
{ my $o = Bar.new; { my $*OUT = $o; 1.say; 2.put }; is $o.text, '1|2|', '.say and .put' }
{ my $o = Bar.new; { my $*ERR = $o; note 1 }; is $o.text, '1|', 'note' }
{ my $o = Bar.new; { my $*ERR = $o; warn 'w' }; ok $o.text.starts-with('w|'), 'warn' }
{ my $o = Trap.new; { my $*OUT = $o; say 1 }; is $o.text, "1\n", 'a class without its own nl-out' }
