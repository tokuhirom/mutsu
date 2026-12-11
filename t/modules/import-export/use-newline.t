use Test;

plan 10;

sub outside-pragma { "\n".ords.join(',') }

{
    use newline :crlf;
    is "\n".ords.join(','), '13,10', 'a double quote expands the lexical newline';
    is qq[\n].ords.join(','), '13,10', 'qq inherits the lexical newline';
    is q[\n].ords.join(','), '92,110', 'q leaves the escape literal';
    is "\n".encode('ascii'), Buf.new(0x0D, 0x0A), 'encoding does not translate the escaped newline again';
    is "\x0a".encode('ascii'), Buf.new(0x0A), 'encoding preserves an explicit LF';
    is outside-pragma(), '10', 'a called routine uses its own lexical mode';
    {
        use newline :cr;
        is "\n".ords.join(','), '13', 'a nested pragma overrides the enclosing mode';
    }
    is "\n".ords.join(','), '13,10', 'leaving the nested block restores CRLF';
}

is "\n".encode('ascii'), Buf.new(0x0A), 'newline mode is lexically scoped';
is Buf.new(0x0D, 0x0A).decode('ascii').ords.join(','), '13,10', 'decoding preserves the input newline';
