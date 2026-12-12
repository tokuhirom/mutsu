grammar NestedMyGrammarExport {
    my grammar In { token t { a } }
    token Q is export { <.In::t> }
}
