# Grammar actions run at reduction for more rules

A rule call runs its action the moment the rule reduces, unless the matcher
suspects the rule can re-enter itself without consuming input (left
recursion). That check treated every named call as possibly matching the
empty string, and could not name `<!>`, so ordinary rules were handled as
left-recursive and their actions only ran after the whole parse. A grammar
whose actions keep state between rules, such as TestML's, then built the
wrong tree, and every TestML and YAML test file died (#22243). The check now works out whether the called rule can match empty, and
treats `<!>` as a call of nothing.
