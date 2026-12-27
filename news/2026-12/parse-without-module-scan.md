# mutsu-syntax can parse without reading other files

`mutsu_syntax::parse` looks the modules a source uses up in the file system and scans their exports, so its result could depend on the current directory (`use lib 'lib'`). `ParseOptions::default().with_module_scan(false)` switches that off: a `use Foo` is then treated like one whose module is not found, except for the modules built into the crate. The default is unchanged.
