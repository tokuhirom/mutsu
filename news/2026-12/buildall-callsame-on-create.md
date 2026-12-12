# A user BUILDALL's callsame builds a `.CREATE`d instance

A user `method BUILDALL(|c) { callsame }` called directly on an instance made
by `.CREATE` left every attribute unset: the `Mu.BUILDALL` deferral base always
handed the receiver back, which is only right inside `bless`, where mutsu has
already built the instance before it runs the user hook. The hook now records
the instance it runs for, and the deferral base builds any other receiver from
its `%attrinit` (without re-entering the user `BUILDALL`), as rakudo's build
plan does (#20621).
