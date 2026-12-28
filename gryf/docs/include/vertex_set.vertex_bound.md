Returns an upper bound on vertex IDs currently in use, that is, a value
greater than any vertex ID in the graph (or zero if the graph is empty).

This might be useful in algorithms that use arrays. Before using this, check
whether [`CompactIdMap`](crate::core::id::CompactIdMap) returned by
[`vertex_id_map`](crate::core::VertexSet::vertex_id_map) doesn't satisfy your
needs first.





