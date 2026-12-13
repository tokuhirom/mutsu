use Test;
use lib $?FILE.IO.parent(2).add('lib').Str;

# A NativeCall `is native` sub is a Sub with a role mixed in
# (`Sub+{NativeCall::Native[...]}`). When a module hands one out through
# `sub EXPORT`, a sub of the importing module calling it must find it, the
# same as a plain routine from the hook. It used to die "Unknown function"
# (Compress::Bzip2's compressToBlob, Net::Ethereum t/12.t). Checked against
# rakudo.

use HookNativeSubImporter;

plan 3;

is HookNativeSubImporter::plain-len('abcd'), 4, "the importer's sub calls the hook's plain routine";
is HookNativeSubImporter::native-len('abcd'), 4, "the importer's sub calls the hook's native routine";
is exported-native-len('abcde'), 5, "...and so does the importer's exported sub";
