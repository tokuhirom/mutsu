use Test;

# A buffer whose elements are wider than a byte keeps whole elements in every
# operation, not the low byte of each.

plan 28;

is-deeply buf16.new(256) ~ buf16.new(1), buf16.new(256, 1), 'buf16 ~ buf16';
is-deeply Buf[int16].new(-1) ~ Buf[int16].new(300), Buf[int16].new(-1, 300), 'signed elements ~';
is-deeply "é".encode("utf16") ~ "あ".encode("utf16"), utf16.new(233, 12354), 'utf16 ~ utf16';
is-deeply buf8.new(1) ~ buf16.new(256), Buf.new(1, 0), 'a mixed pair is a Buf of low bytes';
my $grown = buf16.new(1);
$grown ~= buf16.new(500);
is-deeply $grown, buf16.new(1, 500), '~= on a buf16';
is-deeply ([~] buf16.new(256), buf16.new(1), buf16.new(2)), buf16.new(256, 1, 2), '[~] of buf16';

is-deeply ~^buf16.new(1), buf16.new(65534), '~^ of a buf16';
is-deeply ~^buf64.new(0), buf64.new(2**64 - 1), '~^ of a buf64';
is-deeply ~^Buf[int32].new(-5, 5), Buf[int32].new(4, -6), '~^ of signed elements';

nok buf16.new(256) eq buf16.new(0), 'eq looks at whole elements';
nok buf16.new(256) ~~ buf16.new(0), '~~ looks at whole elements';
nok ([eq] buf16.new(256), buf16.new(0)), '[eq] looks at whole elements';
ok buf16.new(256) eq buf16.new(256), 'equal wide buffers are eq';
ok buf8.new(1) eq buf16.new(1), 'eq compares numbers across widths';
nok Buf[int8].new(-1) eq buf8.new(255), 'the sign counts';
is buf16.new(1) cmp buf16.new(257), Less, 'cmp: 1 before 257';
is buf16.new(256) cmp buf16.new(1), More, 'cmp: 256 after 1';
is Buf[int8].new(-1) cmp Buf[int8].new(1), Less, 'cmp of signed elements';
is buf8.new(2) cmp buf8.new(1, 1), Less, 'the shorter buffer sorts first';
is (buf16.new(256), buf16.new(1), buf16.new(255)).sort.map(*[0]), '1 255 256', 'sort';

throws-like { buf8.new(1) cmp buf16.new(1) }, X::TypeCheck::Binding::Parameter,
    message => "Type check failed in binding to parameter 'other'; expected Buf[uint8] but got Buf[uint16] (Buf[uint16].new(1))",
    'cmp of two buffer types';

is-deeply buf32.new(97, 98).decode, "a\0\0\0b\0\0\0", 'decode reads every byte of a buf32';
is-deeply buf64.new(97).decode("ascii"), "a\0\0\0\0\0\0\0", 'and of a buf64';
is-deeply buf16.new(97, 98).decode, "a\0b\0", 'and of a buf16';

is-deeply Buf[int16].new(-1, 300, 5).batch(2).List, ((-1, 300), (5,)), 'batch hands out elements';
is-deeply Buf[int8].new(-1, 3).batch(1).List, ((-1,), (3,)), 'batch of signed bytes';

{
    my $cat = Proc::Async.new($*EXECUTABLE, '-e', '$*IN.slurp', :w);
    my $done = $cat.start;
    throws-like { await $cat.write(buf16.new(256)) }, Exception,
        message => /'requires a native array of uint8 or int8'/,
        'Proc::Async.write refuses wide elements';
    lives-ok { await $cat.write(Buf[int8].new(65)) }, 'and takes signed bytes';
    $cat.close-stdin;
    await $done;
}
