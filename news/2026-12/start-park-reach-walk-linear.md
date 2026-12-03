# A `start` block over a cyclic call graph no longer stalls before it begins

Before a `start` task runs a frame, mutsu asks whether that frame can reach an `await` it could park on (ADR-19820 §5.5). It answers by walking the routines and methods the frame calls. A method call follows every user method of that name, on any class.

An answer that rested on a frame still being walked (a call cycle) was never remembered, so every path into such a cycle walked it again. With the call graph of a real application (MCP's server over Cro, where widely shared method names close many cycles), the walk took exponential time. The `start` block never began, and MCP's `t/05-server` and `t/15-expanded-coverage` timed out with no output (#20027).

The walk now keeps its provisional answers until the frame they rest on is done, so it visits each routine once.
