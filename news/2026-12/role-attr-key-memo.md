# A mixin's role attribute key is built once per role and name

Reading `$!attr` in a role method of a mixed-in object (`$obj but R`) looks up
the attribute's live cell under `__mutsu_role_attr__\0<role identity>\0<name>`.
`MixinOverrides::role_attribute_key` built that string with `format!` and
interned it on every read. The mixin-marker probe in front of it also built a
`String` per read.

The key is a pure function of the role's identity and the attribute name, so it
is now remembered per pair (`src/value/mixin_role_attr_key.rs`, a bounded
table), and the marker is probed as the memoized `&str`. Upstream NativeCall's
routine wrapper reads five such attributes per native call. A
`EuclideanDistance(CArray[num64], CArray[num64], int32)` call (Find-clusters,
#21074) drops from 156.4k to 148.6k instructions.
