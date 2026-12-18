# A `my` inside an `if` branch keeps only its slot

A variable declared inside an `if`/`elsif`/`else` branch of a routine no
longer keeps a copy in the name-keyed environment, as long as no other
variable of the routine has the same name. Before, every such declaration
wrote its name into the environment, and every exit from the branch removed
it again. On the MCP::Server::Tool::Web `html-to-text` workload, whose
tokenizer declares its locals inside branches, this is 4.2% fewer
instructions (#18274).
