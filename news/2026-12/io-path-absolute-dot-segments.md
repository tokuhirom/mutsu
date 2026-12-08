# `IO::Path.absolute` drops `.` segments

`IO::Path.absolute` returned the joined path as it was: `"/a/./b".IO.absolute`
was `/a/./b`, `"./x".IO.absolute` kept the `/./`, and a relative file's
`.parent.absolute` ended in `/.`. Rakudo's `IO::Spec::Unix.rel2abs` runs the
result through `canonpath`, which removes `.` segments and repeated slashes and
keeps `..`; mutsu now does the same (#20476). App::Platform::Project compares
such paths in its tests.
