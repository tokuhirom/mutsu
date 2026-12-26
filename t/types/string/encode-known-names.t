use Test;

# The encodings rakudo knows, and no others: the labels of the web's encoding
# standard (`big5`, `cp1252`, ...) are refused.

plan 5;

is <utf8 utf-8 utf8-c8 utf8c8 utf-8-c8 utf-16 utf16-le utf-16be ascii latin1 l1
    cp819 ibm819 iso-ir-100 iso_8859-1 windows-932 windows1251 windows-1252
    gb2312 GB18030>.grep({ !defined try "a".encode($_) }).join(' '), '',
    'encode takes each known name';

my @unknown = <us-ascii big5 shift-jis shift_jis euc-jp gbk cp1251 cp1252 ms932
    windows-1250 iso-8859-2 iso-8859-15 iso88591 koi8-r macintosh>;

is-deeply @unknown.grep({ defined try "a".encode($_) }).List, (),
    'encode refuses the others';
is-deeply @unknown.grep({ defined try Buf.new(97).decode($_) }).List, (),
    'decode refuses the others';
throws-like { "a".encode('big5') }, Exception,
    message => "Unknown string encoding 'big5'", 'the error of encode';
is <l1 utf8c8 gb2312 GB18030>.map({ Encoding::Registry.find($_).name }).join(' '),
    'iso-8859-1 utf8-c8 gb2312 gb18030', 'Encoding::Registry finds them';
