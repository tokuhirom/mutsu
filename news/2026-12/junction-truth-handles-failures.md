# The truth of a junction handles the Failures it asks

`my $j = +any("x", "42"); if $j { }; say $j` died with the error of `+"x"`:
the test of the junction asked the Failure for its truth but left it
unhandled. `.so`, `.Bool`, `.defined`, `with`, `//` and `if` on a junction now
handle each Failure they ask, as a test of the Failure itself does.
