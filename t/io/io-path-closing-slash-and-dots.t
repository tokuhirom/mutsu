use Test;

# A path is opened, stated and named in errors as `IO::Path.absolute` writes it:
# without `.` segments and without repeated or closing slashes.

plan 19;

my $dir = $*TMPDIR.add("mutsu-plain-path-{$*PID}-{(^1_000_000).pick}");
mkdir $dir;
LEAVE { try .unlink for $dir.dir; rmdir $dir }

indir $dir, {
    "file".IO.spurt("text");
    ok "file/".IO.e, 'a closing slash does not hide a file';
    ok "file/.".IO.f, 'nor does a closing /.';
    is "$dir/file/".IO.s, 4, '.s of an absolute path with a closing slash';
    is "file/".IO.slurp, 'text', '.slurp';
    is open("file/").get, 'text', 'open';
    is IO::Handle.new(:path("./file/".IO)).open.get, 'text', 'IO::Handle.open of an IO::Path';

    copy "file/", ".//copy/";
    ok "copy".IO.e, 'copy';
    rename "./copy/", "moved/";
    ok "moved".IO.e, 'rename';
    unlink "moved/";
    nok "moved".IO.e, 'unlink';

    my $cwd = $*CWD.absolute;
    sub message(&code) { code(); CATCH { default { return .message } }; 'lived' }
    is message({ "./no//such".IO.slurp }), "Failed to open file $cwd/no/such: No such file or directory", 'the error of slurp';
    is message({ open("./no/./such", :w).self }), "Failed to open file $cwd/no/such: No such file or directory", 'of open';
    is message({ "./no".IO.s.self }), "Failed to find '$cwd/no' while trying to do '.s'", 'of .s';
    like message({ dir("./no/") }), /"'$cwd/no'"/, 'of dir';
    like message({ chdir("./no").self }), /"'$cwd/no'"/, 'of chdir';
    like message({ rmdir("./no/").self; "./no/".IO.rmdir.self }), /"'$cwd/no'"/, 'of rmdir';
    like message({ rename("./no", "./other").self }), /"'$cwd/no' to '$cwd/other'"/, 'of rename';
    like message({ "a/../no".IO.slurp }), /"$cwd/a/../no:"/, 'a .. stays';

    is-deeply dir("$dir//").map(*.Str).List, ("$dir//file",), 'dir names its entries by the path as written';
    is-deeply dir("./").map(*.Str).List, ("./file",), 'a relative one too';
}
