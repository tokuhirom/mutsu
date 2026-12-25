use Test;

# A block with parameters of its own has no `$_` parameter: `$_` is the
# variable of the code around it, and the warning names it (#24305).

plan 7;

sub warning(&code) {
    my $text = '';
    code();
    CONTROL { when CX::Warn { $text ~= .message.lines[0]; .resume } }
    $text
}

my $named = 'Use of uninitialized value $_ of type Any in numeric context';

like warning({ { $^a + $_ }(1) }), /^ $named/, 'a placeholder on the left';
like warning({ { $_ + $^a }(1) }), /^ $named/, 'a placeholder on the right';
like warning({ (-> $a { $a + $_ })(1) }), /^ $named/, 'a pointy block';
my $block = { $^a + $_ };
like warning({ $block(1) }), /^ $named/, 'a block in a variable';
like warning({ (sub ($a) { $a + $_ })(1) }), /^ $named/, 'an anonymous sub';

unlike warning({ { $_ + 1 }(Any) }), /'$_'/, 'the parameter $_ holds a value, no container';
unlike warning({ (-> $a { $a + 1 })(Any) }), /'$a'/, 'nor does any readonly parameter';
