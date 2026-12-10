use Test;
use lib $?FILE.IO.parent(2).add('lib');

# #20874: importing an exported `is native` sub binds only `&name` in the
# importer's pad, as for any other exported sub. It used to add a
# package-qualified `&GLOBAL::name` key that `MY::` listed.

plan 4;

{
    use NativeExportMyStash :subs;
    is-deeply MY::.keys.grep(/tb/).sort.List, <&tb-abs &tb-plain>,
        'MY:: lists the imported native sub under its own name only';
    is tb-abs(-3), 3, 'the imported native sub is callable';
    is tb-plain(7), 7, 'the imported plain sub is callable';
}

nok GLOBAL::<&tb-abs>.defined, 'the import does not install the sub in GLOBAL';
