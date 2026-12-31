# The truth of a regex match no longer builds its captures

`if $s ~~ /b/` asked a match for its truth directly, but `so $s ~~ /b/`,
`!($s ~~ /b/)` and `$m = $s ~~ /b/` built the table of its captures first, which
nothing read. They now ask the match itself; `$0` and the stored match still
build the table when something reads it.
