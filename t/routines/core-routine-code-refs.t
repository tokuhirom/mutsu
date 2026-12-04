use Test;

# Setting routines rakudo has as plain subs that mutsu lacked, or could not
# take as a `&name` value (#20164). Checked against rakudo 2026.11.

plan 15;

for <chown getc shell signal sleep-until uniprops unpolar> -> $name {
    isa-ok ::("&$name"), Sub, "&$name is a Sub";
}

is-deeply uniprops("ab"), ("Ll", "Ll").Seq, 'uniprops gives the General_Category of each char';
is-deeply uniprops("ab", "Script"), ("Latin", "Latin").Seq, 'uniprops takes a property';
is unpolar(2, 0), 2+0i, 'unpolar is $mag.unpolar($angle)';
is &unpolar(1, 0), 1+0i, '... also through its code reference';

my $start = now;
nok sleep-until($start - 1), 'sleep-until an instant in the past is False';
ok sleep-until($start + 0.05), 'sleep-until an instant in the future sleeps, then True';

my $file = $*TMPDIR.add("mutsu-core-chown-$*PID");
$file.spurt: "x";
LEAVE $file.unlink;
is-deeply chown($file.Str, "mutsu-no-such-file-$*PID", :uid(+$*USER)).List, ($file.Str,),
    'chown gives the files whose owner it changed';

my @core = CORE::.keys.grep(*.starts-with("&"));
is-deeply <&chown &getc &shell &signal &sleep-until &uniprops &unpolar>.grep({ $_ ∉ @core }).List, (),
    'CORE:: lists each of them';
