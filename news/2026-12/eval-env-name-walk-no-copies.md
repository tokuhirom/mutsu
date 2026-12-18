# EVAL's scans of the caller's names no longer copy every name

Each string `EVAL` walks its caller's environment a few times to find the names it needs
(term names, `&` routines, lexicals for the isolated unit). Every walk turned each visible
name into a fresh `String` before deciding whether to keep it. The walk now checks each name
in place and copies only the ones it keeps (ADR-22586 D5). The arithmetic `EVAL` of #22586
went from 0.63M to 0.55M instructions per call.
