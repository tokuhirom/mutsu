use Test;
use lib 't/lib-export-type-from-package-block';
use ExportFromPackageBlock;

plan 4;

is BlobStrm.^name, 'Pkg::BlobStrm', 'exported class from a package block';
is Strm.^name, 'Pkg::Strm', 'exported role from a package block';
is BlobStrm.new.hi, 'hi', 'the imported class constructs';
ok BlobStrm.new ~~ Strm, 'and does the imported role';
