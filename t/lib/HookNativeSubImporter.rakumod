# Imports HookNativeSubExporter at its top level, then calls the hook's
# routines from its own subs (Compress::Bzip2 over Compress::Bzip2::Raw).
use HookNativeSubExporter;
unit module HookNativeSubImporter;
our sub native-len(Str $s) { strlen($s) }
our sub plain-len(Str $s) { hook-plain($s) }
sub exported-native-len(Str $s) is export { strlen($s) }
