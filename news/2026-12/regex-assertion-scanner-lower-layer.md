# Regex assertion scanning moves below the parser

The scanner that balances nested angle assertions and embedded code blocks now
lives in a runtime-free leaf module. The regex structural parser and runtime
interpolation use the same scanner, preserving their handling of quoted and
escaped closing delimiters. This is a step toward moving the structural regex
parser below the source parser (#20250).
