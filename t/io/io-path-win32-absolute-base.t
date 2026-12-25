use Test;

# An absolute Win32 path without a volume takes the one of the base (#24151).

plan 5;

is IO::Path::Win32.new("\\\\server\\share\\x").absolute("D:\\x1"),
    "D:\\server\\share\\x", 'a UNC path';
is IO::Path::Win32.new("\\x").absolute("D:\\x1"), "D:\\x", 'a rooted path';
is IO::Path::Win32.new("E:\\x").absolute("D:\\x1"), "E:\\x", 'a path with a volume keeps it';
is IO::Path::Win32.new("x").absolute("D:\\x1"), "D:\\x1\\x", 'a relative path';
is IO::Path::Unix.new("/x").absolute("/y"), "/x", 'a Unix path';
