# CI: the footprint job checks out only what it reads

The `footprint` job fetched the whole history with every file, which took
2 to 15 minutes of its 15-minute limit; the measurement takes 20 seconds. Two
runs were cancelled at the limit and failed `test` with it. It now fetches the
42 commits and the few files it reads, and gives up on a slow package mirror
after two minutes to try again.
