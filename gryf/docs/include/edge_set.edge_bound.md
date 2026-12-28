Returns an upper bound on edge IDs currently in use, that is, a value
greater than any edge ID in the graph (or zero if the graph has no edges).

This might be useful in algorithms that use arrays. Before using this, check
whether [`CompactIdMap`](crate::core::id::CompactIdMap) returned by
[`edge_id_map`](crate::core::EdgeSet::edge_id_map) doesn't satisfy your needs
first.




