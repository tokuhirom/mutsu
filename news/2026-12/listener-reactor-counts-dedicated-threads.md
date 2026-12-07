# Listener reactor test counts dedicated service threads

The async socket listener regression now checks that the shared `sock-conn`
reactor is present and that listeners create no `sock-async` service threads.
New pool workers can briefly inherit the reactor's OS thread name, so counting
every `sock-` task could report a second reactor even though no listener had a
thread of its own. All listener handshakes and close checks remain in the test.
#20385.
