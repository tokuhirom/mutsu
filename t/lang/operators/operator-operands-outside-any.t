use Test;

plan 12;

class M is Mu { }

sub message(&code) { try code(); $!.message.lines[0] }

for (
    'infix:<+>(M:U, Int:D)'       => { M + 1 },
    'infix:<==>(M:U, Int:D)'      => { M == 1 },
    'infix:«(<=)»(M:U, List:D)'   => { M (<=) (1,) },
    'infix:<(elem)>(M:U, List:D)' => { M (elem) (1,) },
    'prefix:<->(M:U)'             => { -M },
) {
    ok message(.value).starts-with("Cannot resolve caller {.key}; none of these signatures match"),
        .key;
}

my $dt = DateTime.new(0);
throws-like { $dt + Inf }, X::Numeric::CannotConvert, message => 'Cannot convert Inf to Int',
    'DateTime + Inf';
throws-like { $dt - Inf }, X::Numeric::CannotConvert, message => 'Cannot convert Inf to Int',
    'DateTime - Inf';
throws-like { $dt + NaN }, X::Numeric::CannotConvert, message => 'Cannot convert NaN to Int',
    'DateTime + NaN';
is ($dt + 1.5).^name, 'Instant', 'DateTime + a finite number';

{
    my $warned;
    my $answer;
    {
        $answer = Cool =~= 1;
        CONTROL { when CX::Warn { $warned = .message.lines[0]; .resume } }
    }
    is $answer, False, 'Cool =~= 1';
    is $warned, 'Use of uninitialized value of type Cool in numeric context', '... warns';
}

my @a = [1, 2], [3, 4];
throws-like { @a['k'; 0]:exists }, X::Str::Numeric, 'a text index beside :exists';
